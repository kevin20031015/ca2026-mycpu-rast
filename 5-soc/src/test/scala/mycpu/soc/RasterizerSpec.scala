package mycpu.soc

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** The rasterizer against [[RasterModel]], on the triangles of [[RasterCases]]. That the model itself
  * is right is the job of [[RasterOracleSpec]].
  *
  * Milestone 1: [[RasterWalker]] against [[RasterModel.coverage]], on the twelve triangles of
  * `m1-vectors-v0.3.csv`, which has their edges too, and [[RasterModel.setup]] and
  * [[RasterModel.quantize]] against the same file.
  *
  * Milestone 2: [[RasterCore]] against [[RasterModel.Frame]]: depth test and depth writes, clear,
  * swap, the cycles each command takes, and a triangle taken while pixels before it are on their way.
  *
  * Milestone 3: Gouraud color: flat colors exactly, and gradients within one step of the exact
  * interpolation ([[RasterOracle.at]]).
  *
  * Milestone 4: perspective-correct texturing with the nearest texel: the texel each pixel takes,
  * against the exact coordinates ([[RasterOracle.at]]), texture wrapping, the texel times the Gouraud
  * color, and the order of texel writes and triangles.
  *
  * Milestone 5: every texel of every level at its own size, the level each pixel takes, the mix of
  * four texels, the four blend modes, and a triangle blended over the one just before it.
  */
class RasterizerSpec extends AnyFlatSpec with ChiselSim {
  import Rasterizer.{
    Add,
    AllTexels,
    Alpha,
    ChannelMax,
    ColorFracBits,
    DepthFracBits,
    DepthMax,
    Height,
    Levels,
    LevelStart,
    Multiply,
    Opaque,
    Pixels,
    TexSize,
    UvFracBits,
    Width,
    WriteDelay
  }
  import RasterModel._
  import RasterCases.{corner, flat, Triangle}

  private val vectors = loadVectors("/rast/m1-vectors-v0.3.csv")

  private def setupOf(id: Int): Setup =
    vectors.find(_.id == id).flatMap(_.setup).getOrElse(fail(s"no valid vector $id"))

  /** The setup of a triangle that is not skipped. */
  private def ready(t: Triangle): Draw = drawOf(t).getOrElse(fail(s"no scan range for $t"))

  private def pixel(x: Int, y: Int): Int = y * Width + x

  private def at(p: Int): String = s"(${p % Width},${p / Width})"

  /** Planes whose values wrap around and leave the depth and channel ranges, to test the stepping. */
  private val wild      = Plane(0x7fff0000L, 0x01234567L, -0x0fedcba9L)
  private val wildColor =
    Seq(
      Plane(0x00ff8000L, 0x00456789L, -0x00abcdefL),
      Plane(-0x10000L, 0x7fedcba9L, 0x10000L),
      Plane(0x1000000L, -0x3333L, 0x12345678L)
    )

  private val wildTex =
    TexPlanes(
      Plane(0x12345678L, -0x00abcdefL, 0x7fffffffL),
      Plane(-0x80000000L, 0x00010000L, -0x01000000L),
      Plane(0x40000000L, 0x0fffffffL, 0x0ccccccdL),
      0
    )

  import RasterCases.{Blue, Green, LowerRight, Red, UpperLeft, White}

  private def pokePlane(b: RasterPlane, p: Plane): Unit = {
    b.start.poke(p.start.S(Rasterizer.PlaneBits.W))
    b.stepX.poke(p.stepX.S(Rasterizer.PlaneBits.W))
    b.stepY.poke(p.stepY.S(Rasterizer.PlaneBits.W))
  }

  private def pokeSetup(b: RasterSetup, s: Setup, z: Plane, color: Seq[Plane], tex: TexPlanes): Unit = {
    b.xmin.poke(s.xmin.U)
    b.ymin.poke(s.ymin.U)
    b.xmax.poke(s.xmax.U)
    b.ymax.poke(s.ymax.U)
    for ((ed, i) <- s.edges.zipWithIndex) {
      b.edge(i).e.poke(ed.e.S(Rasterizer.EdgeBits.W))
      b.edge(i).stepX.poke(ed.stepX.S(Rasterizer.EdgeBits.W))
      b.edge(i).stepY.poke(ed.stepY.S(Rasterizer.EdgeBits.W))
    }
    pokePlane(b.z, z)
    for ((p, k) <- color.zipWithIndex) pokePlane(b.color(k), p)
    pokePlane(b.s, tex.s)
    pokePlane(b.t, tex.t)
    pokePlane(b.q, tex.q)
  }

  // ---- RasterWalker ----

  /** What one scan gave: the fragments (y * 320 + x) in the order they left, the cycles from the
    * setup handshake to `busy` low, and the cycles in which a fragment waited for `ready`.
    */
  private case class Scan(frags: Seq[Int], cycles: Int, stalls: Int)

  private def init(c: RasterWalker): Unit = {
    c.io.setup.valid.poke(false.B)
    c.io.frag.ready.poke(false.B)
    c.reset.poke(true.B)
    c.clock.step()
    c.reset.poke(false.B)
  }

  /** Hands `s` with the wild planes to the walker and takes its fragments, checking the plane values
    * at each; `ready(n, valid)` gives `frag.ready` in a cycle in which `n` fragments have been taken
    * so far.
    */
  private def scan(c: RasterWalker, s: Setup, ready: (Int, Boolean) => Boolean): Scan = {
    pokeSetup(c.io.setup.bits, s, wild, wildColor, wildTex)
    c.io.setup.valid.poke(true.B)
    assert(c.io.setup.ready.peek().litToBoolean, "an idle walker takes a setup")
    c.clock.step()
    c.io.setup.valid.poke(false.B)

    val frags             = ArrayBuffer[Int]()
    var held: Option[Int] = None // the fragment that was offered and not taken in the cycle before
    var cycles            = 0
    var stalls            = 0
    val limit             = 4 * area(s) + 100
    while (c.io.busy.peek().litToBoolean) {
      assert(!c.io.setup.ready.peek().litToBoolean, s"cycle $cycles: a busy walker takes no setup")
      val valid  = c.io.frag.valid.peek().litToBoolean
      val (x, y) = (c.io.frag.bits.x.peek().litValue.toInt, c.io.frag.bits.y.peek().litValue.toInt)
      val p      = pixel(x, y)
      for (h <- held)
        assert(valid && p == h, s"cycle $cycles: the waiting fragment ${at(h)} was dropped or changed")
      if (valid) {
        val bits = c.io.frag.bits
        val got  = (Seq(bits.z) ++ bits.color ++ Seq(bits.s, bits.t, bits.q)).map(_.peek().litValue.toLong)
        val want = (Seq(wild) ++ wildColor ++ Seq(wildTex.s, wildTex.t, wildTex.q)).map(planeAt(_, s, x, y))
        assert(got == want, s"cycle $cycles: the plane values at ${at(p)} are $got, want $want")
      }
      val r = ready(frags.size, valid)
      c.io.frag.ready.poke(r.B)
      if (valid && r) frags += p
      if (valid && !r) stalls += 1
      held = if (valid && !r) Some(p) else None
      c.clock.step()
      cycles += 1
      assert(cycles < limit, "the scan does not end")
    }
    assert(held.isEmpty, "busy fell while a fragment was waiting")
    assert(!c.io.frag.valid.peek().litToBoolean, "a fragment is offered after the scan")
    c.io.frag.ready.poke(false.B)
    Scan(frags.toSeq, cycles, stalls)
  }

  private def firstDifference(got: Seq[Int], want: Seq[Int]): String = {
    val k            = got.zipAll(want, -1, -1).indexWhere { case (g, w) => g != w }
    def show(p: Int) = if (p < 0) "none" else at(p)
    s"fragment $k: got ${show(got.lift(k).getOrElse(-1))}, want ${show(want.lift(k).getOrElse(-1))}"
  }

  behavior of "The M1 vectors (v0.3)"

  it should "give shared edges to exactly one of the two triangles" in {
    val mask = (id: Int) => coverage(setupOf(id)).toSet
    for (v <- vectors if v.setup.isEmpty)
      assert(v.covered == 0, s"ID ${v.id}: a skipped triangle covers nothing")
    for (v <- vectors; s <- v.setup)
      assert(coverage(s).size == v.covered, s"ID ${v.id}: the covered count of the file")

    val square = (for (y <- 10 to 49; x <- 10 to 49) yield pixel(x, y)).toSet
    assert(mask(1) == mask(3), "ID 3 (ID 1 in reverse order) covers the same pixels")
    assert((mask(1) & mask(2)).isEmpty, "ID 1 and ID 2 share no pixel")
    assert((mask(1) | mask(2)) == square, "ID 1 and ID 2 cover x, y = 10 to 49")
    assert(mask(1)(pixel(29, 29)), "(29,29) is in ID 1")
    assert(!mask(1)(pixel(30, 29)) && mask(2)(pixel(30, 29)), "(30,29), on the shared edge, is in ID 2")
    assert(mask(5) == Set(pixel(0, 0)), "ID 5 covers only (0,0)")

    val screen = (0 until Width * Height).toSet
    assert((mask(10) & mask(11)).isEmpty, "ID 10 and ID 11 share no pixel")
    assert((mask(10) | mask(11)) == screen, "ID 10 and ID 11 cover all 76,800 pixels")
  }

  it should "come out of the setup of the model, which skips the degenerate and off-screen triangles" in {
    for (v <- vectors)
      assert(setup(v.vertices) == v.setup, s"ID ${v.id}: the setup of the model differs from the file")
    assert(vectors.filter(_.setup.isEmpty).map(_.id) == Seq(6, 7, 12), "IDs 6, 7 and 12 are skipped")

    // The vertices of IDs 8 and 9 in pixels: negative coordinates, and
    // ties, which round away from zero
    val inPixels = Seq(
      8 -> Seq((-2.05, -2.03), (4.05, -2.03), (-2.05, 4.03)),
      9 -> Seq((-2.015625, -2.015625), (4.015625, -2.015625), (-2.015625, 4.015625))
    )
    for ((id, pixels) <- inPixels) {
      val got = pixels.map { case (x, y) => (quantize(x), quantize(y)) }
      assert(vectors.find(_.id == id).exists(_.vertices == got), s"ID $id: the vertices quantize to $got")
    }
    assert(quantize(10.5) == 336 && quantize(0.0) == 0, "10.5 pixels is 336, and 0 is 0")
  }

  behavior of "RasterWalker"

  it should "cover the pixels of the model in scan order, one pixel per cycle" in {
    simulate(new RasterWalker) { c =>
      init(c)
      for (v <- vectors; s <- v.setup) {
        val got  = scan(c, s, (_, _) => true)
        val want = coverage(s)
        assert(got.frags == want, s"ID ${v.id}: ${firstDifference(got.frags, want)}")
        assert(got.cycles == area(s), s"ID ${v.id}: ${got.cycles} cycles for ${area(s)} pixels")
      }
    }
  }

  it should "hold a fragment that is not taken, and lose or repeat none" in {
    simulate(new RasterWalker) { c =>
      init(c)
      for (id <- Seq(1, 2, 5, 8, 9)) {
        val s    = setupOf(id)
        val want = coverage(s)

        // Three cycles of stall at the first fragment, at the first fragment of every row and at the last
        val event           = (n: Int) => n == 0 || n == want.size - 1 || want(n) / Width != want(n - 1) / Width
        var (lastN, waited) = (-1, 0)
        val atEvents        = (n: Int, valid: Boolean) => {
          if (n != lastN) { lastN = n; waited = 0 }
          if (valid && n < want.size && event(n) && waited < 3) { waited += 1; false }
          else true
        }
        val events = want.indices.count(event)
        val e      = scan(c, s, atEvents)
        assert(e.frags == want, s"ID $id, stalls at events: ${firstDifference(e.frags, want)}")
        assert(e.stalls == 3 * events && e.cycles == area(s) + e.stalls, s"ID $id: one cycle per stall")

        // Random backpressure, seed 1
        val rng = new scala.util.Random(1)
        val r   = scan(c, s, (_, _) => rng.nextBoolean())
        assert(r.frags == want, s"ID $id, random stalls: ${firstDifference(r.frags, want)}")
        assert(r.cycles == area(s) + r.stalls, s"ID $id: one cycle per stall")
      }
    }
  }

  // ---- RasterCore ----

  /** The cycles a clear that writes something takes, from its handshake to the next command. */
  private val ClearCycles = Pixels + 1

  private def init(c: RasterCore): Unit = {
    c.io.cmd.valid.poke(false.B)
    c.io.vblank.poke(false.B)
    c.io.scan.addr.poke(0.U)
    c.io.depth.addr.poke(0.U)
    c.reset.poke(true.B)
    c.clock.step()
    c.reset.poke(false.B)
  }

  /** Steps until the core takes the command on `cmd` (a Clear, a Swap or a Texel waits for the
    * pixels before it), and gives the cycles it waited.
    */
  private def waitReady(c: RasterCore): Int = {
    var n = 0
    while (!c.io.cmd.ready.peek().litToBoolean) {
      c.clock.step()
      n += 1
      assert(n <= WriteDelay + 1, "the core does not take the command")
    }
    n
  }

  /** Hands a command to the core when it takes it, and checks that the core takes the next command
    * of the same kind exactly `cycles` cycles after the handshake.
    */
  private def issue(c: RasterCore, cycles: Int)(fill: RasterCommand => Unit): Unit = {
    fill(c.io.cmd.bits)
    waitReady(c)
    c.io.cmd.valid.poke(true.B)
    c.clock.step()
    c.io.cmd.valid.poke(false.B)
    if (cycles > 1) {
      c.clock.step(cycles - 2)
      assert(!c.io.cmd.ready.peek().litToBoolean, s"the command ends before cycle $cycles")
      c.clock.step()
    }
    assert(c.io.cmd.ready.peek().litToBoolean, s"the command does not end in cycle $cycles")
  }

  private def draw(c: RasterCore, f: Frame, d: Draw): Unit = {
    issue(c, area(d.setup) + 1) { b =>
      b.op.poke(RasterOp.Draw)
      b.draw.mode.poke(d.mode.U)
      b.draw.zTest.poke(d.zTest.B)
      b.draw.zWrite.poke(d.zWrite.B)
      b.draw.texture.poke(d.texture.B)
      b.draw.filter.poke(d.filter.B)
      b.draw.alpha.poke(d.alpha.U)
      b.draw.uvShift.poke(d.tex.uvShift.U)
      pokeSetup(b.draw.setup, d.setup, d.z, d.color, d.tex)
    }
    f.draw(d)
  }

  /** Writes one texel: it takes one cycle. */
  private def upload(c: RasterCore, f: Frame, index: Int, rgb: Int): Unit = {
    issue(c, 1) { b =>
      b.op.poke(RasterOp.Texel)
      b.texel.index.poke(index.U)
      b.texel.rgb.poke(rgb.U)
    }
    f.texel(index, rgb)
  }

  private def clear(c: RasterCore, f: Frame, cl: Clear): Unit = {
    issue(c, if (cl.color || cl.depth) ClearCycles else 1) { b =>
      b.op.poke(RasterOp.Clear)
      b.clear.color.poke(cl.color.B)
      b.clear.depth.poke(cl.depth.B)
      b.clear.colorValue.poke(cl.colorValue.U)
      b.clear.depthValue.poke(cl.depthValue.U)
    }
    f.clear(cl)
  }

  /** A swap: it waits `wait` cycles for the next vertical blank, which swaps the buffers at once. */
  private def swap(c: RasterCore, f: Frame, wait: Int = 20): Unit = {
    val count = c.io.frameCount.peek().litValue
    assert(count == f.frameCount, "the frame count before the swap")
    c.io.cmd.bits.op.poke(RasterOp.Swap)
    waitReady(c)
    c.io.cmd.valid.poke(true.B)
    c.clock.step()
    c.io.cmd.valid.poke(false.B)
    for (i <- 0 until wait) {
      assert(c.io.swapPending.peek().litToBoolean, s"cycle $i of the wait: the swap is pending")
      assert(!c.io.cmd.ready.peek().litToBoolean, s"cycle $i of the wait: no command is taken")
      assert(c.io.frameCount.peek().litValue == count, s"cycle $i of the wait: the frame count holds")
      c.clock.step()
    }
    c.io.vblank.poke(true.B)
    c.clock.step()
    c.io.vblank.poke(false.B)
    assert(!c.io.swapPending.peek().litToBoolean, "the vertical blank ends the swap")
    assert(c.io.frameCount.peek().litValue == count + 1, "the vertical blank counts one frame")
    assert(c.io.cmd.ready.peek().litToBoolean, "the core takes a command after the swap")
    f.swap()
  }

  /** Reads the front color buffer and the depth buffer at `pixels` and compares them with `f`. */
  private def compare(c: RasterCore, f: Frame, pixels: Seq[Int], what: String): Unit = {
    var colorBad, depthBad = Seq.empty[Int]
    for (p <- pixels) {
      c.io.scan.addr.poke(p.U)
      c.io.depth.addr.poke(p.U)
      c.clock.step()
      if (c.io.scan.data.peek().litValue != f.color(f.front)(p)) colorBad :+= p
      if (c.io.depth.data.peek().litValue != f.depth(p)) depthBad :+= p
    }
    def report(bad: Seq[Int], name: String, want: Int => Int) =
      bad.headOption.map(p => f"$what: $name differs at ${bad.size} pixels, first ${at(p)}, want 0x${want(p)}%04x")
    val problems =
      report(colorBad, "the front color", f.color(f.front)(_)).toSeq ++ report(depthBad, "the depth", f.depth(_))
    assert(problems.isEmpty, problems.mkString("; "))
  }

  private val everyPixel = 0 until Pixels

  /** The pixels of the scan range of `s` and a margin of 2 around it. */
  private def around(s: Setup): Seq[Int] =
    for {
      y <- math.max(0, s.ymin - 2) to math.min(Height - 1, s.ymax + 2)
      x <- math.max(0, s.xmin - 2) to math.min(Width - 1, s.xmax + 2)
    } yield pixel(x, y)

  private def waitIdle(c: RasterCore): Unit = {
    var n = 0
    while (c.io.busy.peek().litToBoolean) { c.clock.step(); n += 1; assert(n < 10, "the core stays busy") }
  }

  behavior of "RasterCore"

  it should "clear the back buffer, show it only after a swap and a vertical blank, and count frames" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234, depthValue = DepthMax))
      assert(!c.io.busy.peek().litToBoolean, "a clear ends with its last write")
      clear(c, f, Clear(color = false, depth = false))

      // A vertical blank without a pending swap changes nothing
      c.io.vblank.poke(true.B)
      c.clock.step()
      c.io.vblank.poke(false.B)
      assert(c.io.frameCount.peek().litValue == 0, "no swap, no frame")

      swap(c, f, wait = 100)
      compare(c, f, everyPixel, "after the first swap")

      // The next clear goes into the other buffer, and only its color
      clear(c, f, Clear(color = true, depth = false, colorValue = 0xf800))
      compare(c, f, everyPixel, "the front buffer after the back one is cleared")
      swap(c, f, wait = 0)
      compare(c, f, everyPixel, "after the second swap")

      // Only the depth
      clear(c, f, Clear(color = false, depth = true, depthValue = 0x8000))
      swap(c, f, wait = 3)
      compare(c, f, everyPixel, "after a clear of the depth alone")
      assert(c.io.frameCount.peek().litValue == 3)
    }
  }

  it should "keep the nearer pixel whatever the order of drawing" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f    = new Frame
      val near = ready(RasterCases.Near)
      val far  = ready(RasterCases.Far)
      for ((order, k) <- Seq(Seq(near, far), Seq(far, near)).zipWithIndex) {
        clear(c, f, Clear(color = true, depth = true))
        order.foreach(draw(c, f, _))
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, s"order $k")
      }

      // An empty scan range takes one cycle and writes nothing. So does a sliver between the pixel
      // centers, whose scan range is not empty, in one cycle per pixel of the range
      clear(c, f, Clear(color = true, depth = true))
      draw(c, f, near.copy(setup = near.setup.copy(xmin = 5, ymin = 5, xmax = 4, ymax = 5)))
      draw(c, f, near.copy(setup = near.setup.copy(xmin = 5, ymin = 6, xmax = 5, ymax = 5)))
      val sliver = ready(RasterCases.Sliver)
      assert(area(sliver.setup) > 0 && coverage(sliver.setup).isEmpty, "the sliver covers no pixel of its scan range")
      draw(c, f, sliver)
      swap(c, f)
      compare(c, f, everyPixel, "after empty scan ranges and a sliver")
    }
  }

  it should "take the next triangle while the pixels before it are on their way, and make the other commands wait for them" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame

      // The lower right half of the square, whose last pixel, (49,49), is covered; and a triangle
      // that starts at that pixel
      def square(color: Seq[Double]): Draw = ready(flat(LowerRight, 1000, color))
      val tri                              = square(Red).setup
      val next                             = ready(flat(RasterCases.FromLastPixel, 1000, Blue))
      assert(coverage(tri).last == pixel(49, 49), "(49,49) ends the scan of the square")
      assert((tri.xmax, tri.ymax) == (49, 49), "(49,49) is the end of its scan range")
      assert(coverage(next.setup).head == pixel(49, 49), "(49,49) starts the other")
      assert((next.setup.xmin, next.setup.ymin) == (49, 49), "(49,49) is the start of its scan range")
      val region = (around(tri) ++ around(next.setup) :+ pixel(0, 0)).distinct

      // Draws a triangle; the walker is free while its last pixel is still on its way
      def drawTail(d: Draw): Unit = {
        draw(c, f, d)
        assert(c.io.busy.peek().litToBoolean, "the last pixel is on its way when the walker is free")
      }

      // Checks that a command of kind `op` waits `cycles` cycles before the core takes it
      def waits(op: RasterOp.Type, cycles: Int, what: String): Unit = {
        c.io.cmd.bits.op.poke(op)
        val n = waitReady(c)
        assert(n == cycles, s"$what waits $n cycles, want $cycles")
      }

      // A clear of the depth alone waits until the last pixel is written: that pixel keeps its color
      clear(c, f, Clear(color = true, depth = true))
      drawTail(square(Red))
      waits(RasterOp.Clear, WriteDelay, "a clear after the last pixel")
      clear(c, f, Clear(color = false, depth = true, depthValue = 0x8000))
      swap(c, f)
      compare(c, f, region, "a clear right after the last pixel")

      // A swap waits too, and then the vertical blank comes in the next cycle: the last pixel is shown
      clear(c, f, Clear(color = true, depth = true))
      drawTail(square(Green))
      waits(RasterOp.Swap, WriteDelay, "a swap after the last pixel")
      swap(c, f, wait = 0)
      compare(c, f, region, "a swap right after the last pixel")

      // A texel write waits too: the triangle before it keeps the old texel
      val texelAt = 5 * TexSize + 5 // row 5, column 5
      val onTexel = flat(LowerRight, 1000, White).copy(texels = Seq.fill(3)((5.5, 5.5)), texture = true)
      clear(c, f, Clear(color = true, depth = true))
      upload(c, f, texelAt, 0xff0000)
      drawTail(ready(onTexel))
      waits(RasterOp.Texel, WriteDelay, "a texel write after the last pixel")
      upload(c, f, texelAt, 0x0000ff)
      swap(c, f)
      compare(c, f, region, "a texel write right after a textured triangle")
      assert(f.color(f.front)(pixel(49, 49)) == 0xf800, "(49,49) has the old texel, red")

      // A triangle that starts on the last pixel is taken at once, at the same depth: it reads the
      // depth just written, so, opaque, it fails there
      clear(c, f, Clear(color = true, depth = true))
      drawTail(square(Red))
      waits(RasterOp.Draw, 0, "a triangle after the last pixel")
      draw(c, f, next)
      waitIdle(c)
      swap(c, f)
      compare(c, f, region, "a triangle that starts on the last pixel")
      assert(f.color(f.front)(pixel(49, 49)) == 0xf800, "(49,49) keeps the color of the square")

      // A triangle at once in another mode, with the test and depth writes off: the last pixel
      // writes its depth by the state of its own triangle
      clear(c, f, Clear(color = true, depth = true))
      drawTail(square(Red))
      draw(c, f, Draw(setupOf(5), flatZ(0), flatColor(255, 255, 255), mode = 2, zTest = false, zWrite = false))
      waitIdle(c)
      swap(c, f)
      compare(c, f, region, "a triangle in another mode right after the last pixel")
      assert(f.depth(pixel(49, 49)) == 1000, "(49,49) has the depth of the square")
    }
  }

  it should "follow the depth rule of each mode on ties, write depth only when allowed, and clamp colors" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f   = new Frame
      val tri = ready(flat(UpperLeft, 0, Red)).setup

      def square(depth: Int, color: Seq[Double]): Draw = ready(flat(UpperLeft, depth, color))
      def step(what: String, draws: Draw*): Unit       = {
        clear(c, f, Clear(color = true, depth = true))
        draws.foreach(draw(c, f, _))
        waitIdle(c)
        swap(c, f)
        compare(c, f, around(tri), what)
      }
      val base = square(1000, Blue)
      for (mode <- 0 to 3) {
        // The same depth again: opaque fails (<), the others pass (<=)
        step(s"a tie in mode $mode", base, square(1000, Red).copy(mode = mode))
        // Nearer: every mode passes, and only opaque writes its depth
        step(s"nearer in mode $mode", base, square(500, Red).copy(mode = mode))
        // Farther with the test off: every mode passes, and only opaque writes its depth, as in the reference
        step(s"the test off in mode $mode", base, square(60000, Red).copy(mode = mode, zTest = false))
      }
      step("zWrite off", base, square(500, Red).copy(zWrite = false))
      step("zWrite off, then a farther one passes", square(500, Red).copy(zWrite = false), base)
      step("the test off, zWrite off", base, square(60000, Red).copy(zTest = false, zWrite = false))
      // A sloped plane that crosses a flat one, and a plane whose values leave the depth range
      step("crossing planes", base, ready(RasterCases.Crossing))
      val raw = coverage(tri).map(p => planeAt(wild, tri, p % Width, p / Width) >> DepthFracBits)
      assert(raw.exists(_ < 0) && raw.exists(_ > DepthMax), "the wild plane leaves the depth range at both ends")
      step("depths clamped at both ends", base.copy(z = wild))

      // Color planes, sloped, whose channels leave 0 to 255 at both ends
      val shaded = ready(RasterCases.ColorsOutOfRange)
      val chan   =
        for (pl <- shaded.color; p <- coverage(tri)) yield planeAt(pl, tri, p % Width, p / Width) >> ColorFracBits
      assert(chan.exists(_ < 0) && chan.exists(_ > ChannelMax), "the shaded planes leave 0 to 255 at both ends")
      step("color planes clamped at both ends", shaded)
      step("wild color planes", shaded.copy(color = wildColor))
    }
  }

  it should "shade flat colors exactly, and gradients and negative slopes within one step of exact interpolation" in {
    // The planes round each value to 1/65536 of a channel step. Over at most 319 steps in x and 239
    // in y, a plane value stays within 280/65536 < 0.005 of the exact one, so its channel, the
    // floor, lies above the exact value minus 1.005 and below it plus 0.005. It is mostly the exact
    // value floored, and can be one more or one less when the exact value is within 0.005 of an
    // integer
    def precise(what: String, t: Triangle, d: Draw): Unit =
      for (p <- coverage(d.setup)) {
        val exact = RasterOracle.at(t, p).color
        val got   = gouraudAt(d, p % Width, p / Width)
        for (k <- 0 until 3) {
          val below = math.min(ChannelMax.toDouble, math.max(0.0, exact(k))) - got(k)
          assert(below > -0.005 && below < 1.005, s"$what: channel $k at ${at(p)} is ${got(k)}, exactly ${exact(k)}")
        }
      }

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame

      // Flat colors side by side, over a background they all differ from: the planes step by 0,
      // and RGB565 drops the low 3, 2 and 3 bits of R, G and B
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234))
      for ((t, _) <- RasterCases.FlatColors) {
        draw(c, f, ready(t))
      }
      waitIdle(c)
      swap(c, f)
      compare(c, f, everyPixel, "flat colors")
      for ((t, want) <- RasterCases.FlatColors; p <- coverage(ready(t).setup)) {
        val got = f.color(f.front)(p)
        assert(got == want, f"flat colors: ${at(p)} is 0x$got%04x, want 0x$want%04x")
      }

      // Triangles with a color at each vertex, checked against exact interpolation and then drawn
      def shade(what: String, triangles: Seq[Triangle]): Unit = {
        clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234))
        for (t <- triangles) {
          val d = ready(t)
          assert(coverage(d.setup).nonEmpty, s"$what: the triangle covers no pixel")
          precise(what, t, d)
          draw(c, f, d)
        }
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, what)
      }
      shade("a gradient over the whole screen", RasterCases.ScreenGradient)
      shade("negative slopes and steep colors", Seq(RasterCases.NegativeSlopes, RasterCases.SteepColors))
      val down  = ready(RasterCases.NegativeSlopes).color
      val steep = ready(RasterCases.SteepColors).color
      assert(down.forall(pl => pl.stepX < 0 && pl.stepY < 0), "every channel steps down in x and in y")
      assert(steep.forall(_.stepY > (60L << ColorFracBits)), "the steep colors step by more than 60 a row")
    }
  }

  // ---- Milestone 4: texturing ----

  /** The texel at column `x`, row `y` of the coordinate texture. Its RGB565 is x << 9 | y << 2, so
    * with a white Gouraud color each pixel shows which texel it took: [[texelOf]].
    */
  private def coordTexel(x: Int, y: Int): Int = {
    val r = (x >> 2) << 3
    val g = (((x & 3) << 4) | (y >> 3)) << 2
    val b = (y & 7) << 5
    (r << 16) | (g << 8) | b
  }

  /** The (column, row) of the coordinate texture that an RGB565 pixel shows. */
  private def texelOf(color: Int): (Int, Int) = (color >> 9, (color >> 2) & 127)

  /** Writes the coordinate texture, all 16,384 texels. */
  private def uploadCoordTexture(c: RasterCore, f: Frame): Unit =
    for (y <- 0 until TexSize) {
      for (x <- 0 until TexSize) {
        upload(c, f, y * TexSize + x, coordTexel(x, y))
      }
    }

  /** `a` wrapped to 0 to 127, as GL_REPEAT does with a texel coordinate. */
  private def wrap(a: Int): Int = Math.floorMod(a, TexSize)

  /** How far `a` is from the nearest whole number. */
  private def fromWhole(a: Double): Double = math.abs(a - math.rint(a))

  behavior of "RasterCore texturing (milestone 4)"

  it should "take the nearest texel, and wrap texel coordinates below 0 and from 128 on (GL_REPEAT)" in {
    for (y <- 0 until TexSize) {
      for (x <- 0 until TexSize) {
        val t      = coordTexel(x, y)
        val rgb565 = (((t >> 16) & 0xff) >> 3) << 11 | (((t >> 8) & 0xff) >> 2) << 5 | ((t & 0xff) >> 3)
        assert(rgb565 == (x << 9 | y << 2), s"the coordinate texel ($x,$y) shows ${rgb565.toHexString}")
      }
    }

    // Two mappings over the whole screen, with w = 1 (no perspective). At every pixel center the
    // texel coordinates are at least 0.15 from a texel edge, so the nearest texel is certain:
    //   1. one texel per pixel, u = x - 200 and v = y + 300: u is below 0 on the left, v is 300 to 540
    //   2. two texels per pixel to the left, u = -2x + 0.3, and half a texel per row, v = y/2 + 0.1
    def check(
        c: RasterCore,
        f: Frame,
        what: String,
        halves: Seq[Triangle],
        uOf: Double => Double,
        vOf: Double => Double
    ) = {
      clear(c, f, Clear(color = true, depth = true))
      for (t <- halves) {
        draw(c, f, ready(t))
      }
      swap(c, f)
      compare(c, f, everyPixel, what)
      for (y <- 0 until Height) {
        for (x <- 0 until Width) {
          val want = (wrap(math.floor(uOf(x + 0.5)).toInt), wrap(math.floor(vOf(y + 0.5)).toInt))
          val got  = texelOf(f.color(f.front)(pixel(x, y)))
          assert(got == want, s"$what: ${at(pixel(x, y))} took the texel $got, want $want")
        }
      }
    }

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      uploadCoordTexture(c, f)
      check(c, f, "one texel per pixel", RasterCases.WrapShift, RasterCases.uShift, RasterCases.vShift)
      check(c, f, "a negative slope and a slope below one", RasterCases.WrapBack, RasterCases.uBack, RasterCases.vHalf)
    }
  }

  it should "take the texel of the exact perspective-correct coordinates, away from texel edges" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      uploadCoordTexture(c, f)
      clear(c, f, Clear(color = true, depth = true))
      for (t <- RasterCases.Floor) {
        draw(c, f, ready(t))
      }
      swap(c, f)
      compare(c, f, everyPixel, "a floor in perspective")

      var covered       = 0
      var checked       = 0
      var affineDiffers = 0
      var worst         = 0.0
      for (t <- RasterCases.Floor) {
        val d = ready(t)
        for (p <- coverage(d.setup)) {
          val x     = p % Width
          val y     = p / Width
          val exact = RasterOracle.at(t, p)
          val u     = exact.u
          val v     = exact.v
          covered += 1

          // The coordinates of the model, which are those of the hardware, against the exact ones
          val (uHw, vHw) = uvAt(d, x, y)
          worst = math.max(worst, math.abs(Math.IEEEremainder(uHw / 512.0 - u, TexSize)))
          worst = math.max(worst, math.abs(Math.IEEEremainder(vHw / 512.0 - v, TexSize)))

          // Interpolating s straight across the screen would take another texel here
          val uAffine = RasterOracle.at(t.copy(ws = Seq(1.0, 1.0, 1.0)), p).u
          if (math.floor(uAffine) != math.floor(u)) affineDiffers += 1

          // Away from texel edges, the texel to take is certain
          if (fromWhole(u) > 1.0 / 32 && fromWhole(v) > 1.0 / 32) {
            checked += 1
            val want = (wrap(math.floor(u).toInt), wrap(math.floor(v).toInt))
            val got  = texelOf(f.color(f.front)(p))
            assert(got == want, s"${at(p)} took the texel $got, exactly ($u, $v)")
          }
        }
      }
      assert(worst < 1.0 / 32, s"the coordinates are up to $worst texels from the exact ones")
      assert(checked > covered * 3 / 4, s"only $checked of $covered pixels are away from texel edges")
      assert(affineDiffers > covered / 4, s"straight interpolation differs at only $affineDiffers of $covered pixels")
      info(
        f"$covered pixels, $checked away from texel edges; coordinates within $worst%.4f texels of exact; " +
          s"straight interpolation would take another column at $affineDiffers"
      )
    }
  }

  it should "multiply the texel by the Gouraud color, and leave the texture out when texturing is off" in {
    // Texel, Gouraud color, and the RGB565 of texel * color / 255 rounded down, worked out by hand
    val texels = Seq((200, 100, 50), (255, 255, 255), (101, 101, 101), (255, 0, 128))
    val colors = Seq((255, 255, 255), (128, 64, 32), (100, 100, 100), (255, 255, 0))
    val wants  = Seq(
      0xcb26, // white keeps the texel: 200 >> 3 = 25, 100 >> 2 = 25, 50 >> 3 = 6
      0x8204, // a white texel gives the color: 128 >> 3 = 16, 64 >> 2 = 16, 32 >> 3 = 4
      0x2124, // 101 * 100 / 255 = 39.6, so 39 in every channel: 4, 9, 4
      0xf800  // 0 in the texel or in the color gives 0
    )

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234))
      // Case k: a triangle whose every pixel takes texel k (row 0, column k)
      for (k <- 0 until 4) {
        val (tr, tg, tb) = texels(k)
        val (r, g, b)    = colors(k)
        upload(c, f, k, (tr << 16) | (tg << 8) | tb)
        val d = ready(
          Triangle(
            Seq(corner(40 * k + 2, 2), corner(40 * k + 2, 38), corner(40 * k + 38, 2)),
            Seq.fill(3)(500.0),
            Seq.fill(3)(Seq(r.toDouble, g.toDouble, b.toDouble)),
            Seq.fill(3)((k + 0.5, 0.5)),
            texture = true
          )
        )
        draw(c, f, d)
        for (p <- coverage(d.setup)) {
          val got = f.color(f.back)(p)
          assert(got == wants(k), f"case $k: the model gives 0x$got%04x, want 0x${wants(k)}%04x")
        }
      }

      // A Gouraud gradient times the coordinate texture, in perspective
      uploadCoordTexture(c, f)
      draw(c, f, ready(RasterCases.ShadedTexture))

      // Texturing off, with texture planes that are not zero: the Gouraud color alone
      val plain = ready(flat(Seq(corner(200, 120), corner(200, 230), corner(310, 120)), 100, Green))
      draw(c, f, plain.copy(tex = wildTex.copy(uvShift = 17)))
      swap(c, f)
      compare(c, f, everyPixel, "texels times the Gouraud color, and texturing off")
      for (p <- coverage(plain.setup)) {
        assert(f.color(f.front)(p) == 0x07e0, s"texturing off: ${at(p)} is not the green of the Gouraud color")
      }
    }
  }

  // ---- Milestone 5: levels of the texture, filtering and blending ----

  /** Random texels for every level, seed 1. */
  private val randomTexels = {
    val rng = new scala.util.Random(1)
    Seq.fill(AllTexels)(rng.nextInt(1 << 24))
  }

  behavior of "RasterCore levels, filtering and blending (milestone 5)"

  it should "show every texel of every level, each level drawn at its own size" in {
    // 21,845 texels of random colors. A pixel of level l lies exactly on one texel, at
    // (column, row) = its place in the picture
    val texels = randomTexels
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      for (i <- 0 until AllTexels) {
        upload(c, f, i, texels(i))
      }
      upload(c, f, AllTexels, 0x123456) // past the last texel: writes nothing
      clear(c, f, Clear(color = true, depth = true))
      for (t <- RasterCases.EveryTexel.flatten) {
        draw(c, f, ready(t))
      }
      waitIdle(c)
      swap(c, f)
      compare(c, f, everyPixel, "every texel of every level")

      var seen = 0
      for (((x0, y0), level) <- RasterCases.LevelCorners.zipWithIndex) {
        val size = TexSize >> level
        for (row <- 0 until size) {
          for (col <- 0 until size) {
            val texel = channels(texels(LevelStart(level) + row * size + col))
            val want  = pack(texel(0), texel(1), texel(2))
            val p     = pixel(x0 + col, y0 + row)
            val got   = f.color(f.front)(p)
            assert(got == want, f"level $level, column $col, row $row: ${at(p)} is 0x$got%04x, want 0x$want%04x")
            seen += 1
          }
        }
      }
      assert(seen == AllTexels)
      info(s"$seen texels, each seen in its own pixel")
    }
  }

  it should "take level l from 2^l texels per pixel on, whichever of the four slopes is the largest" in {
    // Each level has one color, so the picture shows the level
    val levelColors = Seq(0xff0000, 0x00ff00, 0x0000ff, 0xffff00, 0xff00ff, 0x00ffff, 0xffffff, 0x808080)
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      for (level <- 0 until Levels) {
        val size = TexSize >> level
        for (i <- 0 until size * size) {
          upload(c, f, LevelStart(level) + i, levelColors(level))
        }
      }
      def check(what: String, triangles: Seq[Triangle], want: (Triangle, Int) => Int): Int = {
        clear(c, f, Clear(color = true, depth = true))
        triangles.foreach(t => draw(c, f, ready(t)))
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, what)
        var pixels = 0
        for (t <- triangles; p <- coverage(ready(t).setup)) {
          val level = want(t, p)
          val texel = channels(levelColors(level))
          val color = pack(texel(0), texel(1), texel(2))
          val got   = f.color(f.front)(p)
          assert(got == color, f"$what: ${at(p)} is 0x$got%04x, want 0x$color%04x, level $level")
          pixels += 1
        }
        pixels
      }
      for ((triangles, level) <- RasterCases.LevelPictures) {
        for (t <- triangles; p <- coverage(ready(t).setup)) {
          val d = ready(t)
          assert(levelAt(d, p % Width, p / Width) == level, s"the model at ${at(p)}: not level $level")
        }
      }
      val levelOf = RasterCases.LevelPictures.flatMap { case (triangles, level) => triangles.map(_ -> level) }.toMap
      val pixels  = check("the scales of the levels", RasterCases.LevelPictures.flatMap(_._1), (t, _) => levelOf(t))
      info(
        s"${RasterCases.LevelScales.size} scales in 4 directions, $pixels pixels, each at the level worked out by hand"
      )

      // A floor: the level goes up with the distance
      val counts = Array.fill(Levels)(0)
      check(
        "a filtered floor",
        RasterCases.FilteredFloor,
        (t, p) => {
          val level = RasterOracle.level(RasterOracle.at(t, p).scale)
          counts(level) += 1
          level
        }
      )
      assert(counts.count(_ > 0) >= 4, "the floor has at least four levels")
      info(s"a floor in perspective: pixels at level 0 to 7: ${counts.mkString(", ")}")
    }
  }

  it should "mix the four texels around the coordinates, also across the edge of the texture" in {
    // Red of the texels at (column, row); all others are black
    val reds =
      Seq((0, 0) -> 0, (1, 0) -> 200, (0, 1) -> 100, (1, 1) -> 60, (127, 0) -> 240, (0, 127) -> 80, (127, 127) -> 40)
    // u and v for the whole triangle, and the red worked out by hand. The center of texel 0 is at 0.5
    val cases = Seq(
      (0.5, 0.5, 0),    // on the center of (0,0)
      (1.5, 0.5, 200),  // on the center of (1,0)
      (1.0, 0.5, 100),  // halfway between them: (0 + 200) / 2
      (0.75, 0.5, 50),  // a quarter of the way: 200 / 4
      (0.5, 1.0, 50),   // halfway between (0,0) and (0,1): (0 + 100) / 2
      (1.0, 1.0, 90),   // in the middle of four: (0 + 200 + 100 + 60) / 4
      (0.0, 0.5, 120),  // halfway between column 127 and column 0: (240 + 0) / 2
      (0.5, 0.0, 40),   // halfway between row 127 and row 0: (80 + 0) / 2
      (0.0, 0.0, 90),   // the corner of the texture: (40 + 80 + 240 + 0) / 4
      (128.0, 0.0, 90), // the same corner, one texture further
      (1.25, 0.5, 150)  // three quarters of the way: 200 * 3 / 4
    )
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      for (i <- 0 until AllTexels) {
        upload(c, f, i, 0)
      }
      for (((col, row), red) <- reds) {
        upload(c, f, row * TexSize + col, red << 16)
      }
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234))
      for (((u, v, red), k) <- cases.zipWithIndex) {
        val corners = Seq(corner(24 * k + 2, 2), corner(24 * k + 2, 22), corner(24 * k + 22, 2))
        val t       = flat(corners, 500, White).copy(texels = Seq.fill(3)((u, v)), texture = true, filter = true)
        val d       = ready(t)
        draw(c, f, d)
        for (p <- coverage(d.setup)) {
          val got = f.shadeAt(d, p % Width, p / Width)
          assert(got == Seq(red, 0, 0), s"($u, $v): the model gives $got, want red $red")
        }
      }
      waitIdle(c)
      swap(c, f)
      compare(c, f, everyPixel, "mixed texels")
      info(s"${cases.size} positions worked out by hand")
    }
  }

  it should "blend with the color that is there by the four modes" in {
    // The old color, the new one, the mode, alpha, and the RGB565 color worked out by hand. The old
    // color is stored in 5, 6 and 5 bits: (200, 100, 50) is kept as 25, 25, 6 and read as (206, 101, 49)
    val old   = Seq(200.0, 100.0, 50.0)
    val grey  = Seq(100.0, 100.0, 100.0)
    val half  = Seq(128.0, 128.0, 128.0)
    val cases = Seq(
      (old, grey, Opaque, 0, 0x632c),     // the new color, whatever alpha is: 12, 25, 12
      (old, grey, Alpha, 255, 0x632c),    // all of the new color
      (old, grey, Alpha, 0, 0xcb26),      // none of it: the old color, unchanged
      (Red, Blue, Alpha, 128, 0x7810),    // red 255 * 127 / 255 = 127, blue 255 * 128 / 255 = 128: 15, 0, 16
      (old, grey, Add, 0, 0xfe52),        // 306, 201, 149, and red stops at 255: 31, 50, 18
      (old, half, Multiply, 0, 0x6183),   // 206 * 128 / 255 = 103, 101 * 128 / 255 = 50, 49 * 128 / 255 = 24: 12, 12, 3
      (old, White, Multiply, 0, 0xcb26),  // white leaves the old color as it is
      (White, grey, Multiply, 0, 0x632c), // and white under it gives the new color
      (Red, White, Add, 0, 0xffff)        // 510, 255, 255
    )
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      clear(c, f, Clear(color = true, depth = true))
      for (((under, over, mode, alpha, want), k) <- cases.zipWithIndex) {
        val corners = Seq(corner(34 * k + 2, 2), corner(34 * k + 2, 32), corner(34 * k + 32, 2))
        val first   = ready(flat(corners, 1000, under))
        // The second one lies at the same depth: opaque would fail there, so it gets no depth test
        val second = ready(flat(corners, 1000, over).copy(mode = mode, alpha = alpha, zTest = mode != Opaque))
        draw(c, f, first)
        draw(c, f, second)
        for (p <- coverage(second.setup)) {
          val got = f.color(f.back)(p)
          assert(got == want, f"case $k: the model gives 0x$got%04x, want 0x$want%04x")
        }
      }
      waitIdle(c)
      swap(c, f)
      compare(c, f, everyPixel, "the blend modes")
      info(s"${cases.size} colors worked out by hand")
    }
  }

  it should "blend over a triangle that was drawn just before" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame

      // A scan range of one pixel, (0,0), ten times in a row: a triangle starts every 2 cycles, while the
      // pixels of the ones before it are still on their way. Each adds 8 to every channel
      val step  = Seq(8.0, 8.0, 8.0)
      val dot   = Seq((0L, 0L), (47L, 0L), (0L, 47L))
      val added = ready(flat(dot, 500, step).copy(mode = Add))
      assert(area(added.setup) == 1 && coverage(added.setup) == Seq(pixel(0, 0)))
      clear(c, f, Clear(color = true, depth = true))
      for (_ <- 0 until 10) {
        draw(c, f, added)
      }
      waitIdle(c)
      swap(c, f)
      compare(c, f, everyPixel, "one pixel, ten times")
      assert(f.color(f.front)(pixel(0, 0)) == 0x528a, "the pixel holds 10 times 8: 10, 20, 10")

      // A picture with a gradient, then the same triangles at once in each mode
      for (mode <- 0 to 3) {
        clear(c, f, Clear(color = true, depth = true, colorValue = 0x7bef))
        for (t <- RasterCases.ScreenGradient) {
          draw(c, f, ready(t))
          draw(c, f, ready(t.copy(mode = mode, alpha = 100)))
        }
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, s"a triangle over itself in mode $mode")
      }
    }
  }

  /** Draws the triangles, 100 a frame, and compares every frame with the model. A frame draws over
    * the buffer shown two swaps before, and over the depth of every frame before.
    */
  private def drawFrames(draws: Seq[Draw]): Unit =
    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      for (i <- 0 until AllTexels) {
        upload(c, f, i, randomTexels(i))
      }
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x0000, depthValue = DepthMax))
      swap(c, f)
      clear(c, f, Clear(color = true, depth = false, colorValue = 0x0000))
      for ((frame, k) <- draws.grouped(100).zipWithIndex) {
        frame.foreach(draw(c, f, _))
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, s"after triangle ${100 * k + frame.size}")
      }
      info(s"${draws.size} triangles, ${draws.map(d => coverage(d.setup).size).sum} covered pixels")
    }

  behavior of "RasterCore on random triangles"

  it should "match the model on 1,000 random triangles, seed 1" in {
    val draws = RasterCases.random(1000).flatMap(drawOf(_))
    assert(draws.size == 1000)
    drawFrames(draws)
  }

  it should "match the model on 300 thin triangles, seed 4, with the filter on and off" in {
    val thin = RasterCases.thin(300) ++ Seq(RasterCases.ThinNearest, RasterCases.StepRoundsUp)
    drawFrames(thin.flatMap(drawOf(_)) ++ thin.map(_.copy(filter = false)).flatMap(drawOf(_)))
  }

  it should "match the model on 200 triangles whose planes are random numbers" in {
    // These planes belong to no vertices, so the oracle has nothing to say about them. They leave
    // every range and wrap around
    val rng               = new scala.util.Random(3)
    def anyPlane(): Plane = Plane(rng.nextInt().toLong, rng.nextInt().toLong, rng.nextInt().toLong)
    val draws             = for (d <- RasterCases.random(200).flatMap(drawOf(_))) yield {
      d.copy(
        z = anyPlane(),
        color = Seq.fill(3)(anyPlane()),
        tex = TexPlanes(anyPlane(), anyPlane(), anyPlane(), rng.nextInt(32))
      )
    }
    drawFrames(draws)
  }
}

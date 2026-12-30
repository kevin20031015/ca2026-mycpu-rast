package mycpu.soc

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** The rasterizer against [[RasterModel]].
  *
  * Milestone 1: [[RasterWalker]] against [[RasterModel.coverage]], on the twelve triangles of
  * `m1-vectors-v0.3.csv`, which has their edges too, and [[RasterModel.setup]] and
  * [[RasterModel.quantize]] against the same file.
  *
  * Milestone 2: [[RasterCore]] against [[RasterModel.Frame]]: depth test and depth writes, clear,
  * swap, the cycles each command takes, and a triangle taken while pixels before it are on their way.
  *
  * Milestone 3: Gouraud color: flat colors exactly, and gradients within one step of the exact
  * interpolation ([[RasterModel.exactAt]]).
  *
  * Milestone 4: perspective-correct texturing with the nearest texel: the texel each pixel takes,
  * against the exact coordinates ([[RasterModel.exactUv]]), texture wrapping, the texel times the
  * Gouraud color, and the order of texel writes and triangles.
  */
class RasterizerSpec extends AnyFlatSpec with ChiselSim {
  import Rasterizer.{
    ChannelMax,
    ColorFracBits,
    DepthFracBits,
    DepthMax,
    Height,
    Level0Texels,
    Pixels,
    TexSize,
    UvFracBits,
    Width,
    WriteDelay
  }
  import RasterModel._

  private val vectors = loadVectors("/rast/m1-vectors-v0.3.csv")

  private def setupOf(id: Int): Setup =
    vectors.find(_.id == id).flatMap(_.setup).getOrElse(fail(s"no valid vector $id"))

  private def verticesOf(id: Int): Seq[(Long, Long)] =
    vectors.find(_.id == id).map(_.vertices).getOrElse(fail(s"no vector $id"))

  private def pixel(x: Int, y: Int): Int = y * Width + x

  private def at(p: Int): String = s"(${p % Width},${p / Width})"

  /** The point (x, y) in whole pixels, as a vertex in 1/32 pixel. */
  private def corner(x: Int, y: Int): (Long, Long) = (x * 32L, y * 32L)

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

  private val (red, green, blue, white) =
    (flatColor(255, 0, 0), flatColor(0, 255, 0), flatColor(0, 0, 255), flatColor(255, 255, 255))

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
      val near = Draw(setupOf(1), flatZ(1000), color = red)     // the 40 x 40 square, upper left half
      val far  = Draw(setupOf(10), flatZ(50000), color = green) // the upper left half of the frame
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
      draw(c, f, Draw(Setup(5, 5, 4, 5, setupOf(1).edges), flatZ(0), color = white))
      draw(c, f, Draw(Setup(5, 6, 5, 5, setupOf(1).edges), flatZ(0), color = white))
      val sliver =
        setup(Seq((20.0, 20.5), (23.0, 23.5), (20.1, 20.5)).map { case (x, y) => (quantize(x), quantize(y)) })
          .getOrElse(fail("the sliver has no scan range"))
      assert(area(sliver) > 0 && coverage(sliver).isEmpty, "the sliver covers no pixel of its scan range")
      draw(c, f, Draw(sliver, flatZ(0), color = white))
      swap(c, f)
      compare(c, f, everyPixel, "after empty scan ranges and a sliver")
    }
  }

  it should "take the next triangle while the pixels before it are on their way, and make the other commands wait for them" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f    = new Frame
      val tri  = setupOf(2) // the lower right half of the square, whose last pixel, (49,49), is covered
      val next = setup(Seq(corner(49, 49), corner(60, 49), corner(49, 60))).getOrElse(fail("no triangle"))
      assert(coverage(tri).last == pixel(49, 49) && (tri.xmax, tri.ymax) == (49, 49), "(49,49) ends the scan of ID 2")
      assert(coverage(next).head == pixel(49, 49) && (next.xmin, next.ymin) == (49, 49), "(49,49) starts the other")
      val region = (around(tri) ++ around(next) :+ pixel(0, 0)).distinct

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
      drawTail(Draw(tri, flatZ(1000), red))
      waits(RasterOp.Clear, WriteDelay, "a clear after the last pixel")
      clear(c, f, Clear(color = false, depth = true, depthValue = 0x8000))
      swap(c, f)
      compare(c, f, region, "a clear right after the last pixel")

      // A swap waits too, and then the vertical blank comes in the next cycle: the last pixel is shown
      clear(c, f, Clear(color = true, depth = true))
      drawTail(Draw(tri, flatZ(1000), green))
      waits(RasterOp.Swap, WriteDelay, "a swap after the last pixel")
      swap(c, f, wait = 0)
      compare(c, f, region, "a swap right after the last pixel")

      // A texel write waits too: the triangle before it keeps the old texel
      val texelAt = 5 * TexSize + 5 // row 5, column 5
      val onTexel = texPlanes(verticesOf(2), Seq.fill(3)((5.5, 5.5)), Seq.fill(3)(1.0), tri)
      clear(c, f, Clear(color = true, depth = true))
      upload(c, f, texelAt, 0xff0000)
      drawTail(Draw(tri, flatZ(1000), white, tex = onTexel, texture = true))
      waits(RasterOp.Texel, WriteDelay, "a texel write after the last pixel")
      upload(c, f, texelAt, 0x0000ff)
      swap(c, f)
      compare(c, f, region, "a texel write right after a textured triangle")
      assert(f.color(f.front)(pixel(49, 49)) == 0xf800, "(49,49) has the old texel, red")

      // A triangle that starts on the last pixel is taken at once, at the same depth: it reads the
      // depth just written, so, opaque, it fails there
      clear(c, f, Clear(color = true, depth = true))
      drawTail(Draw(tri, flatZ(1000), red))
      waits(RasterOp.Draw, 0, "a triangle after the last pixel")
      draw(c, f, Draw(next, flatZ(1000), blue))
      waitIdle(c)
      swap(c, f)
      compare(c, f, region, "a triangle that starts on the last pixel")
      assert(f.color(f.front)(pixel(49, 49)) == 0xf800, "(49,49) keeps the color of ID 2")

      // A triangle at once in another mode, with the test and depth writes off: the last pixel
      // writes its depth by the state of its own triangle
      clear(c, f, Clear(color = true, depth = true))
      drawTail(Draw(tri, flatZ(1000), red))
      draw(c, f, Draw(setupOf(5), flatZ(0), white, mode = 2, zTest = false, zWrite = false))
      waitIdle(c)
      swap(c, f)
      compare(c, f, region, "a triangle in another mode right after the last pixel")
      assert(f.depth(pixel(49, 49)) == 1000, "(49,49) has the depth of ID 2")
    }
  }

  it should "follow the depth rule of each mode on ties, write depth only when allowed, and clamp colors" in {
    simulate(new RasterCore) { c =>
      init(c)
      val f                                      = new Frame
      val tri                                    = setupOf(1)
      def step(what: String, draws: Draw*): Unit = {
        clear(c, f, Clear(color = true, depth = true))
        draws.foreach(draw(c, f, _))
        waitIdle(c)
        swap(c, f)
        compare(c, f, around(tri), what)
      }
      val base = Draw(tri, flatZ(1000), color = blue)
      for (mode <- 0 to 3) {
        // The same depth again: opaque fails (<), the others pass (<=)
        step(s"a tie in mode $mode", base, Draw(tri, flatZ(1000), color = red, mode = mode))
        // Nearer: every mode passes, and only opaque writes its depth
        step(s"nearer in mode $mode", base, Draw(tri, flatZ(500), color = red, mode = mode))
        // Farther with the test off: every mode passes, and only opaque writes its depth, as in the reference
        step(s"the test off in mode $mode", base, Draw(tri, flatZ(60000), color = red, mode = mode, zTest = false))
      }
      step("zWrite off", base, Draw(tri, flatZ(500), color = red, zWrite = false))
      step("zWrite off, then a farther one passes", Draw(tri, flatZ(500), color = red, zWrite = false), base)
      step("the test off, zWrite off", base, Draw(tri, flatZ(60000), color = red, zTest = false, zWrite = false))
      // A sloped plane that crosses a flat one, and a plane whose values leave the depth range
      step(
        "crossing planes",
        base,
        Draw(
          tri,
          zPlane(Seq((320L, 320L), (1600L, 320L), (320L, 1600L)), Seq(0.0, 2000.0, 2000.0), tri),
          color = red
        )
      )
      val raw = coverage(tri).map(p => planeAt(wild, tri, p % Width, p / Width) >> DepthFracBits)
      assert(raw.exists(_ < 0) && raw.exists(_ > DepthMax), "the wild plane leaves the depth range at both ends")
      step("depths clamped at both ends", Draw(tri, wild, color = red))

      // Color planes, sloped, whose channels leave 0 to 255 at both ends
      val corners = Seq((320L, 320L), (1600L, 320L), (320L, 1600L))
      val rgbs    = Seq(Seq(-60.0, 300.0, 128.0), Seq(300.0, 128.0, -60.0), Seq(128.0, -60.0, 300.0))
      val shaded  = colorPlanes(corners, rgbs, tri)
      val chan    = for (pl <- shaded; p <- coverage(tri)) yield planeAt(pl, tri, p % Width, p / Width) >> ColorFracBits
      assert(chan.exists(_ < 0) && chan.exists(_ > ChannelMax), "the shaded planes leave 0 to 255 at both ends")
      step("color planes clamped at both ends", Draw(tri, flatZ(500), shaded))
      step("wild color planes", Draw(tri, flatZ(500), wildColor))
    }
  }

  it should "shade flat colors exactly, and gradients and negative slopes within one step of exact interpolation" in {
    // The planes round each value to 1/65536 of a channel step. Over at most 319 steps in x and 239
    // in y, a plane value stays within 280/65536 < 0.005 of the exact one, so its channel, the
    // floor, lies above the exact value minus 1.005 and below it plus 0.005. It is mostly the exact
    // value floored, and can be one more or one less when the exact value is within 0.005 of an
    // integer
    def precise(what: String, vertices: Seq[(Long, Long)], rgbs: Seq[Seq[Double]], s: Setup, planes: Seq[Plane]) =
      for (k <- 0 until 3; p <- coverage(s)) {
        val (x, y) = (p % Width, p / Width)
        val exact  = math.min(ChannelMax.toDouble, math.max(0.0, exactAt(vertices, rgbs.map(_(k)), x, y)))
        val got    = math.min(ChannelMax.toLong, math.max(0L, planeAt(planes(k), s, x, y) >> ColorFracBits))
        assert(exact - got > -0.005 && exact - got < 1.005, s"$what: channel $k at ${at(p)} is $got, exactly $exact")
      }

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame

      // Flat colors side by side, over a background they all differ from: the planes step by 0,
      // and RGB565 drops the low 3, 2 and 3 bits of R, G and B
      val flats = Seq(
        (0, 0, 0)       -> 0x0000,
        (255, 255, 255) -> 0xffff,
        (255, 0, 0)     -> 0xf800,
        (0, 255, 0)     -> 0x07e0,
        (0, 0, 255)     -> 0x001f,
        (7, 3, 7)       -> 0x0000,
        (8, 4, 8)       -> 0x0821,
        (128, 64, 200)  -> 0x8219
      )
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234))
      val placed = for ((((r, g, b), want), k) <- flats.zipWithIndex) yield {
        val s = setup(Seq(corner(40 * k + 2, 2), corner(40 * k + 38, 2), corner(40 * k + 2, 38)))
          .getOrElse(fail(s"flat color $k: no triangle"))
        draw(c, f, Draw(s, flatZ(500), flatColor(r, g, b)))
        (s, want)
      }
      waitIdle(c)
      swap(c, f)
      compare(c, f, everyPixel, "flat colors")
      for ((s, want) <- placed; p <- coverage(s))
        assert(f.color(f.front)(p) == want, f"flat colors: ${at(p)} is 0x${f.color(f.front)(p)}%04x, want 0x$want%04x")

      // Triangles with a color at each vertex, checked against exact interpolation and then drawn;
      // the R, G and B planes of each triangle are returned
      def shade(what: String, triangles: Seq[Seq[((Long, Long), Seq[Double])]]): Seq[Seq[Plane]] = {
        clear(c, f, Clear(color = true, depth = true, colorValue = 0x1234))
        val planes = for (t <- triangles) yield {
          val (vertices, rgbs) = t.unzip
          val s                = setup(vertices).getOrElse(fail(s"$what: no triangle"))
          val rgb              = colorPlanes(vertices, rgbs, s)
          assert(coverage(s).nonEmpty, s"$what: the triangle covers no pixel")
          precise(what, vertices, rgbs, s, rgb)
          draw(c, f, Draw(s, flatZ(500), rgb))
          rgb
        }
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, what)
        planes
      }
      // The whole screen: two triangles that share the diagonal, red, green, blue and white corners
      val (tl, tr, bl, br) = (corner(0, 0), corner(Width, 0), corner(0, Height), corner(Width, Height))
      val (r, g, b, w) = (Seq(255.0, 0.0, 0.0), Seq(0.0, 255.0, 0.0), Seq(0.0, 0.0, 255.0), Seq(255.0, 255.0, 255.0))
      shade("a gradient over the whole screen", Seq(Seq(tl -> r, tr -> g, bl -> b), Seq(tr -> g, br -> w, bl -> b)))
      // Every channel darker to the right and downward, and a sliver from black to white across
      // three rows, whose steps are large
      val Seq(down, sliver) = shade(
        "negative slopes and a sliver",
        Seq(
          Seq(
            corner(20, 20)  -> Seq(250.0, 240.0, 230.0),
            corner(200, 20) -> Seq(10.0, 5.0, 0.0),
            corner(20, 200) -> Seq(0.0, 10.0, 20.0)
          ),
          Seq(
            corner(5, 5)   -> Seq(0.0, 0.0, 0.0),
            corner(300, 6) -> Seq(128.0, 128.0, 128.0),
            corner(5, 8)   -> Seq(255.0, 255.0, 255.0)
          )
        )
      )
      assert(down.forall(pl => pl.stepX < 0 && pl.stepY < 0), "every channel steps down in x and in y")
      assert(sliver.forall(_.stepY > (60L << ColorFracBits)), "the sliver steps by more than 60 a row")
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

  /** A textured triangle with a white Gouraud color, from the vertices in whole pixels, their texel
    * coordinates and their w; and its vertices in 1/32 pixel.
    */
  private def texturedTriangle(
      corners: Seq[(Int, Int)],
      sts: Seq[(Double, Double)],
      ws: Seq[Double]
  ): (Draw, Seq[(Long, Long)]) = {
    val vertices = corners.map { case (x, y) => corner(x, y) }
    val s        = setup(vertices).getOrElse(fail(s"no triangle at $corners"))
    (Draw(s, flatZ(500), white, tex = texPlanes(vertices, sts, ws, s), texture = true), vertices)
  }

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
    val names                          = Seq("one texel per pixel", "a negative slope and a slope below one")
    def uOf(k: Int, x: Double): Double = if (k == 0) x - 200 else -2 * x + 0.3
    def vOf(k: Int, y: Double): Double = if (k == 0) y + 300 else y / 2 + 0.1
    val halves = Seq(Seq((0, 0), (0, Height), (Width, 0)), Seq((Width, 0), (0, Height), (Width, Height)))

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      uploadCoordTexture(c, f)
      for (k <- 0 until 2) {
        clear(c, f, Clear(color = true, depth = true))
        for (h <- halves) {
          val sts    = h.map { case (x, y) => (uOf(k, x), vOf(k, y)) }
          val (d, _) = texturedTriangle(h, sts, Seq(1.0, 1.0, 1.0))
          draw(c, f, d)
        }
        swap(c, f)
        compare(c, f, everyPixel, names(k))
        for (y <- 0 until Height) {
          for (x <- 0 until Width) {
            val u    = uOf(k, x + 0.5)
            val v    = vOf(k, y + 0.5)
            val want = (wrap(math.floor(u).toInt), wrap(math.floor(v).toInt))
            val got  = texelOf(f.color(f.front)(pixel(x, y)))
            assert(got == want, s"${names(k)}: ${at(pixel(x, y))} took the texel $got, want $want")
          }
        }
      }
    }
  }

  it should "take the texel of the exact perspective-correct coordinates, away from texel edges" in {
    // A floor seen at a slant, in two triangles: the near edge at the bottom (w = 1), the far edge
    // higher up (w = 6), and 4 x 4 repeats of the texture
    val corners = Seq((10, 230), (310, 230), (250, 40), (70, 40))
    val sts     = Seq((0.0, 0.0), (512.0, 0.0), (512.0, 512.0), (0.0, 512.0))
    val ws      = Seq(1.0, 1.0, 6.0, 6.0)
    val halves  = Seq(Seq(0, 1, 2), Seq(0, 2, 3))

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      uploadCoordTexture(c, f)
      clear(c, f, Clear(color = true, depth = true))
      val draws = ArrayBuffer[Draw]()
      for (h <- halves) {
        val (d, _) = texturedTriangle(h.map(corners(_)), h.map(sts(_)), h.map(ws(_)))
        draw(c, f, d)
        draws += d
      }
      swap(c, f)
      compare(c, f, everyPixel, "a floor in perspective")

      var covered       = 0
      var checked       = 0
      var affineDiffers = 0
      var worst         = 0.0
      for (k <- 0 until 2) {
        val d        = draws(k)
        val vertices = halves(k).map(i => corner(corners(i)._1, corners(i)._2))
        val hst      = halves(k).map(sts(_))
        val hw       = halves(k).map(ws(_))
        for (p <- coverage(d.setup)) {
          val x      = p % Width
          val y      = p / Width
          val (u, v) = exactUv(vertices, hst, hw, x, y)
          covered += 1

          // The coordinates of the model, which are those of the hardware, against the exact ones
          val q   = planeAt(d.tex.q, d.setup, x, y)
          val uHw = texCoord(planeAt(d.tex.s, d.setup, x, y), q, d.tex.uvShift) / 512.0
          val vHw = texCoord(planeAt(d.tex.t, d.setup, x, y), q, d.tex.uvShift) / 512.0
          worst = math.max(worst, math.abs(Math.IEEEremainder(uHw - u, TexSize)))
          worst = math.max(worst, math.abs(Math.IEEEremainder(vHw - v, TexSize)))

          // Interpolating s straight across the screen would take another texel here
          val uAffine = exactAt(vertices, hst.map(_._1), x, y)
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
        val corners  = Seq((40 * k + 2, 2), (40 * k + 2, 38), (40 * k + 38, 2))
        val vertices = corners.map { case (x, y) => corner(x, y) }
        val s        = setup(vertices).getOrElse(fail(s"case $k: no triangle"))
        val tex      = texPlanes(vertices, Seq.fill(3)((k + 0.5, 0.5)), Seq.fill(3)(1.0), s)
        draw(c, f, Draw(s, flatZ(500), flatColor(r, g, b), tex = tex, texture = true))
        for (p <- coverage(s)) {
          val got = f.color(f.back)(p)
          assert(got == wants(k), f"case $k: the model gives 0x$got%04x, want 0x${wants(k)}%04x")
        }
      }

      // A Gouraud gradient times the coordinate texture, in perspective
      uploadCoordTexture(c, f)
      val (shaded, vertices) =
        texturedTriangle(
          Seq((10, 50), (10, 230), (300, 50)),
          Seq((0.0, 0.0), (0.0, 180.0), (290.0, 0.0)),
          Seq(1.0, 2.0, 3.0)
        )
      val rgbs = Seq(Seq(255.0, 0.0, 30.0), Seq(0.0, 255.0, 200.0), Seq(128.0, 128.0, 255.0))
      draw(c, f, shaded.copy(color = colorPlanes(vertices, rgbs, shaded.setup)))

      // Texturing off, with texture planes that are not zero: the Gouraud color alone
      val plain = setup(Seq(corner(200, 120), corner(200, 230), corner(310, 120))).getOrElse(fail("no triangle"))
      draw(c, f, Draw(plain, flatZ(100), flatColor(0, 255, 0), tex = wildTex.copy(uvShift = 17)))
      swap(c, f)
      compare(c, f, everyPixel, "texels times the Gouraud color, and texturing off")
      for (p <- coverage(plain)) {
        assert(f.color(f.front)(p) == 0x07e0, s"texturing off: ${at(p)} is not the green of the Gouraud color")
      }
    }
  }

  it should "match the model on 1,000 random triangles, seed 1" in {
    val rng                      = new scala.util.Random(1)
    def triangle(): Option[Draw] = {
      val (cx, cy) = (rng.between(-40.0, Width + 40.0), rng.between(-40.0, Height + 40.0))
      val vertices = Seq.fill(3)((quantize(cx + rng.between(-48.0, 48.0)), quantize(cy + rng.between(-48.0, 48.0))))
      val zs       = Seq.fill(3)(rng.between(0.0, DepthMax.toDouble))
      val rgbs     = Seq.fill(3)(Seq.fill(3)(rng.between(0.0, ChannelMax + 1.0)))
      val sts      = Seq.fill(3)((rng.between(-300.0, 300.0), rng.between(-300.0, 300.0)))
      val ws       = Seq.fill(3)(rng.between(1.0, 20.0))
      def chance(p: Double) = rng.nextDouble() < p
      def anyPlane()        = Plane(rng.nextInt().toLong, rng.nextInt().toLong, rng.nextInt().toLong)
      setup(vertices).map { s =>
        val z     = if (chance(0.8)) zPlane(vertices, zs, s) else anyPlane()
        val color = if (chance(0.8)) colorPlanes(vertices, rgbs, s) else Seq.fill(3)(anyPlane())
        val tex   =
          if (chance(0.8)) texPlanes(vertices, sts, ws, s)
          else TexPlanes(anyPlane(), anyPlane(), anyPlane(), rng.nextInt(32))
        Draw(
          s,
          z,
          color,
          mode = rng.nextInt(4),
          zTest = chance(0.9),
          zWrite = chance(0.9),
          tex = tex,
          texture = chance(0.5)
        )
      }
    }
    val draws  = Iterator.continually(triangle()).flatten.take(1000).toSeq
    val texels = Seq.fill(Level0Texels)(rng.nextInt(1 << 24))

    simulate(new RasterCore) { c =>
      init(c)
      val f = new Frame
      for (i <- 0 until Level0Texels) {
        upload(c, f, i, texels(i))
      }
      // Both color buffers cleared, then ten frames of 100 triangles, each compared: a frame draws
      // over the buffer shown two swaps before, and over the depth of every frame before
      clear(c, f, Clear(color = true, depth = true, colorValue = 0x0000, depthValue = DepthMax))
      swap(c, f)
      clear(c, f, Clear(color = true, depth = false, colorValue = 0x0000))
      for ((frame, k) <- draws.grouped(100).zipWithIndex) {
        frame.foreach(draw(c, f, _))
        waitIdle(c)
        swap(c, f)
        compare(c, f, everyPixel, s"after random triangle ${100 * k + frame.size}")
      }
      info(s"${draws.size} triangles, ${draws.map(d => coverage(d.setup).size).sum} covered pixels")
    }
  }
}

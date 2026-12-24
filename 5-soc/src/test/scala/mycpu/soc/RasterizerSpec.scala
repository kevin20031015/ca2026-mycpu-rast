package mycpu.soc

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** The rasterizer against [[RasterModel]].
  *
  * Milestone 1: [[RasterWalker]] against [[RasterModel.coverage]], on the twelve triangles of
  * `m1-vectors-v0.3.csv`, which has their edges too.
  */
class RasterizerSpec extends AnyFlatSpec with ChiselSim {
  import Rasterizer.{Height, Width}
  import RasterModel._

  private val vectors = loadVectors("/rast/m1-vectors-v0.3.csv")

  private def setupOf(id: Int): Setup =
    vectors.find(_.id == id).flatMap(_.setup).getOrElse(fail(s"no valid vector $id"))

  private def pixel(x: Int, y: Int): Int = y * Width + x

  private def at(p: Int): String = s"(${p % Width},${p / Width})"

  private def pokeSetup(b: RasterSetup, s: Setup): Unit = {
    b.xmin.poke(s.xmin.U)
    b.ymin.poke(s.ymin.U)
    b.xmax.poke(s.xmax.U)
    b.ymax.poke(s.ymax.U)
    for ((ed, i) <- s.edges.zipWithIndex) {
      b.edge(i).e.poke(ed.e.S(Rasterizer.EdgeBits.W))
      b.edge(i).stepX.poke(ed.stepX.S(Rasterizer.EdgeBits.W))
      b.edge(i).stepY.poke(ed.stepY.S(Rasterizer.EdgeBits.W))
    }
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

  /** Hands `s` to the walker and takes its fragments; `ready(n, valid)` gives `frag.ready` in a
    * cycle in which `n` fragments have been taken so far.
    */
  private def scan(c: RasterWalker, s: Setup, ready: (Int, Boolean) => Boolean): Scan = {
    pokeSetup(c.io.setup.bits, s)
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
}

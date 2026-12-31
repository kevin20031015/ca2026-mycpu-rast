package mycpu.soc

import org.scalatest.flatspec.AnyFlatSpec

/** [[RasterModel]] against [[RasterOracle]]: the covered pixels are the same, and the depth, the
  * color and the texture coordinates of each pixel are close to the exact ones.
  *
  * No hardware runs here. [[RasterizerSpec]] compares the hardware with the model, bit for bit, on
  * the same triangles.
  */
class RasterOracleSpec extends AnyFlatSpec {
  import Rasterizer.{ChannelMax, DepthMax, TexSize, UvFracBits, Width}

  /** How far the model may be from the exact values (task page, "Bit-exact model"): 1 in a stored
    * depth, 1 in a color channel of 8 bits, and 1/16 texel.
    */
  private val DepthLimit = 1
  private val ColorLimit = 1
  private val TexelLimit = 1.0 / 16

  /** What a list of triangles gave: how many there were, how many were skipped, the pixels, and the
    * largest differences. `depthOff` and `colorOff` count the values that are not equal.
    */
  private final class Tally {
    var triangles  = 0
    var skipped    = 0
    var pixels     = 0
    var depthWorst = 0
    var depthOff   = 0
    var colorWorst = 0
    var colorOff   = 0
    var texelWorst = 0.0

    def report: String = {
      val skips = if (skipped > 0) s" ($skipped skipped)" else ""
      f"$triangles triangles$skips, $pixels pixels, coverage equal; largest differences: " +
        f"depth $depthWorst (at $depthOff pixels), color $colorWorst (in $colorOff channels), texel $texelWorst%.4f"
    }
  }

  private def at(p: Int): String = s"(${p % Width},${p / Width})"

  /** The pixels the model draws for a triangle; none when setup skips it. */
  private def modelCoverage(vertices: Seq[(Long, Long)]): Seq[Int] =
    RasterModel.setup(vertices).map(RasterModel.coverage(_)).getOrElse(Seq.empty)

  /** Checks that the model and the oracle draw the same pixels. */
  private def sameCoverage(what: String, got: Seq[Int], want: Seq[Int]): Unit = {
    val missing = want.toSet -- got
    val extra   = got.toSet -- want
    assert(
      missing.isEmpty && extra.isEmpty,
      s"$what: the model misses ${missing.size} pixels, first ${missing.toSeq.sorted.headOption.map(at)}, " +
        s"and draws ${extra.size} too many, first ${extra.toSeq.sorted.headOption.map(at)}"
    )
    assert(got.size == want.size, s"$what: the model draws a pixel twice")
  }

  /** Compares the model with the oracle on one triangle, and adds it to `tally`. */
  private def check(what: String, t: RasterCases.Triangle, tally: Tally): Unit = {
    val want = RasterOracle.covered(t.vertices)
    tally.triangles += 1
    RasterModel.drawOf(t) match {
      case None =>
        assert(want.isEmpty, s"$what: the model skips a triangle that covers ${want.size} pixels")
        tally.skipped += 1
      case Some(d) =>
        sameCoverage(what, RasterModel.coverage(d.setup), want)
        for (p <- want) {
          val exact = RasterOracle.at(t, p)
          val x     = p % Width
          val y     = p / Width
          tally.pixels += 1

          val depth     = RasterModel.depthAt(d, x, y)
          val depthDiff = math.abs(depth - RasterOracle.stored(exact.depth, DepthMax))
          assert(depthDiff <= DepthLimit, s"$what: the depth at ${at(p)} is $depth, exactly ${exact.depth}")
          tally.depthWorst = math.max(tally.depthWorst, depthDiff)
          if (depthDiff != 0) tally.depthOff += 1

          val color = RasterModel.gouraudAt(d, x, y)
          for (k <- 0 until 3) {
            val colorDiff = math.abs(color(k) - RasterOracle.stored(exact.color(k), ChannelMax))
            assert(colorDiff <= ColorLimit, s"$what: channel $k at ${at(p)} is ${color(k)}, exactly ${exact.color(k)}")
            tally.colorWorst = math.max(tally.colorWorst, colorDiff)
            if (colorDiff != 0) tally.colorOff += 1
          }

          // The model keeps a coordinate within 0 to 128, so compare around that circle
          val (u, v)    = RasterModel.uvAt(d, x, y)
          val scale     = (1 << UvFracBits).toDouble
          val uDiff     = math.abs(Math.IEEEremainder(u / scale - exact.u, TexSize))
          val vDiff     = math.abs(Math.IEEEremainder(v / scale - exact.v, TexSize))
          val texelDiff = math.max(uDiff, vDiff)
          assert(
            texelDiff <= TexelLimit,
            s"$what: the texel coordinates at ${at(p)} are (${u / scale}, ${v / scale}), exactly (${exact.u}, ${exact.v})"
          )
          tally.texelWorst = math.max(tally.texelWorst, texelDiff)
        }
    }
  }

  behavior of "RasterModel, checked by RasterOracle"

  it should "cover the same pixels as the oracle on the 12 triangles of the vector file" in {
    for (v <- RasterModel.loadVectors("/rast/m1-vectors-v0.3.csv")) {
      val want = RasterOracle.covered(v.vertices)
      sameCoverage(s"ID ${v.id}", modelCoverage(v.vertices), want)
      assert(want.size == v.covered, s"ID ${v.id}: the covered count of the file")
      info(s"ID ${v.id}: ${want.size} pixels, equal")
    }
  }

  it should "agree with the oracle on every directed case" in {
    for ((name, triangles) <- RasterCases.Directed) {
      val tally = new Tally
      for (t <- triangles) {
        check(name, t, tally)
      }
      info(s"$name: ${tally.report}")
    }
  }

  it should "agree with the oracle on 1,000 random triangles, seed 1" in {
    val tally = new Tally
    for ((t, k) <- RasterCases.random(1000).zipWithIndex) {
      check(s"random triangle $k", t, tally)
    }
    assert(tally.triangles - tally.skipped == 1000)
    info(tally.report)
  }

  it should "draw every pixel on a shared edge exactly once, on 1,000 random pairs, seed 2" in {
    var pairs   = 0
    var pixels  = 0
    var holes   = 0
    var doubles = 0
    val onEdge  = Array(0, 0) // in the pairs with a random edge, and in those with one through pixel centers
    for ((pair, k) <- RasterCases.pairs(1000).zipWithIndex) {
      val first  = Seq(pair.a, pair.b, pair.c)
      val second = Seq(pair.b, pair.a, pair.d)
      val masks  = Seq(first, second).map { vertices =>
        val got = modelCoverage(vertices)
        sameCoverage(s"pair $k", got, RasterOracle.covered(vertices))
        got.toSet
      }
      val edge = RasterOracle.onEdge(pair.a, pair.b)
      pairs += 1
      pixels += masks(0).size + masks(1).size
      onEdge(k % 2) += edge.size
      doubles += (masks(0) & masks(1)).size
      holes += edge.count(p => !masks(0)(p) && !masks(1)(p))
    }
    assert(pairs == 1000)
    assert(onEdge(1) > 1000, s"only ${onEdge(1)} pixel centers lie on a shared edge")
    assert(holes == 0 && doubles == 0, s"$holes holes and $doubles pixels drawn twice")
    info(
      s"$pairs pairs, $pixels pixels, coverage equal; pixel centers exactly on the shared edge: ${onEdge(0)} in the " +
        s"500 pairs with a random edge, ${onEdge(1)} in the 500 with an edge through pixel centers; " +
        s"$holes holes, $doubles drawn twice"
    )
  }
}

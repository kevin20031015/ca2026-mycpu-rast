package mycpu.soc

import org.scalatest.flatspec.AnyFlatSpec

/** [[RasterModel]] against [[RasterOracle]]: the covered pixels are the same, and the depth, the
  * color and the texture coordinates of each pixel are close to the exact ones.
  *
  * No hardware runs here. [[RasterizerSpec]] compares the hardware with the model, bit for bit, on
  * the same triangles.
  */
class RasterOracleSpec extends AnyFlatSpec {
  import Rasterizer.{AllTexels, ChannelMax, DepthMax, Levels, LevelStart, TexSize, UvFracBits, Width}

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
    var filtered   = 0
    var levelOff   = 0
    var mixWorst   = 0
    var mixOff     = 0

    def report: String = {
      val skips  = if (skipped > 0) s" ($skipped skipped)" else ""
      val filter =
        if (filtered == 0) ""
        else
          s"; $filtered filtered pixels: $levelOff on a level boundary took the other level, " +
            s"filtered color $mixWorst (in $mixOff channels)"
      f"$triangles triangles$skips, $pixels pixels, coverage equal; largest differences: " +
        f"depth $depthWorst (at $depthOff pixels), color $colorWorst (in $colorOff channels), texel $texelWorst%.4f" +
        filter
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

  /** A texture that changes slowly, so that a small difference in the coordinates gives a small
    * difference in the color: red goes up by 4 per column to the middle of the level and down again,
    * green does the same per row, and blue tells the level.
    */
  private def smooth(level: Int, col: Int, row: Int): Seq[Int] = {
    val size = TexSize >> level
    Seq(4 * math.min(col, size - col), 4 * math.min(row, size - row), 32 * level)
  }

  private val smoothTexture = {
    val all = new Array[Int](AllTexels)
    for (level <- 0 until Levels) {
      val size = TexSize >> level
      for (row <- 0 until size; col <- 0 until size) {
        val Seq(r, g, b) = smooth(level, col, row).map(math.min(_, ChannelMax))
        all(LevelStart(level) + row * size + col) = (r << 16) | (g << 8) | b
      }
    }
    all
  }

  /** Compares the level and the filtered color of one pixel with the exact ones. */
  private def checkFilter(what: String, d: RasterModel.Draw, exact: RasterOracle.Pixel, tally: Tally): Unit = {
    val x     = exact.p % Width
    val y     = exact.p / Width
    val level = RasterModel.levelAt(d, x, y)
    val want  = RasterOracle.level(exact.scale)
    tally.filtered += 1
    if (level != want) {
      // The planes are rounded, so within 1/1000 of a boundary either level is right
      val boundary = math.pow(2, math.max(level, want))
      assert(
        math.abs(level - want) == 1 && math.abs(exact.scale / boundary - 1) < 0.001,
        s"$what: ${at(exact.p)} takes level $level, exactly ${exact.scale} texels per pixel"
      )
      tally.levelOff += 1
    }
    val (u, v) = RasterModel.uvAt(d, x, y)
    val got    = RasterModel.texelAt(smoothTexture, level, u, v, d.filter)
    for (k <- 0 until 3) {
      val mixed = RasterOracle.mixed(
        exact.u,
        exact.v,
        level,
        TexSize >> level,
        (col, row) => math.min(smooth(level, col, row)(k), ChannelMax).toDouble
      )
      val diff = math.abs(got(k) - RasterOracle.stored(mixed, ChannelMax))
      assert(diff <= ColorLimit, s"$what: the filtered channel $k at ${at(exact.p)} is ${got(k)}, exactly $mixed")
      tally.mixWorst = math.max(tally.mixWorst, diff)
      if (diff != 0) tally.mixOff += 1
    }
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
          if (t.filter) checkFilter(what, d, exact, tally)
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

  it should "agree with the oracle on 5,000 thin triangles, seed 4, with the filter on and off" in {
    val triangles = RasterCases.thin(5000)
    for (filter <- Seq(true, false)) {
      val name  = if (filter) "filter on" else "filter off"
      val tally = new Tally
      for ((t, k) <- triangles.zipWithIndex) {
        check(s"thin triangle $k, $name", t.copy(filter = filter), tally)
      }
      info(s"$name: ${tally.report}")
    }
  }

  it should "blend within 1 of the exact formula, for every new and old value, mode and alpha" in {
    var cases = 0L
    var off   = 0L
    for (mode <- 0 to 3) {
      // Only mode 1 uses alpha
      for (alpha <- if (mode == 1) 0 to ChannelMax else Seq(77)) {
        for (now <- 0 to ChannelMax; old <- 0 to ChannelMax) {
          val got  = RasterModel.blend(mode, alpha, now, old)
          val want = math.floor(RasterOracle.blended(mode, alpha, now, old) + 1e-9).toInt
          if (math.abs(got - want) > 1) fail(s"mode $mode, alpha $alpha: $now over $old gives $got, want $want")
          if (got != want) off += 1
          cases += 1
        }
      }
    }
    info(s"$cases cases, largest difference 1 (in $off cases)")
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

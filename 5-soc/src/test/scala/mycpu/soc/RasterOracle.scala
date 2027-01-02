package mycpu.soc

import scala.collection.mutable.ArrayBuffer

/** A second way to compute what a triangle must draw, to check [[RasterModel]].
  *
  * The hardware and the model follow the same steps, so a mistake in the steps is in both and the
  * comparison between them does not see it. The oracle uses no code of the model and none of its
  * steps: no scan range, no start value and step, no fixed point. It looks at every pixel of the
  * screen, decides with 64-bit integers whether its center is inside, and takes a weighted average
  * of the three vertices in floating point.
  */
object RasterOracle {
  private val Width  = 320
  private val Height = 240

  /** The exact values at the center of a pixel: `p` is y * 320 + x, `u` and `v` are in texels, and
    * `scale` is how many texels u or v moves, at most, from this pixel to the next one to the right or
    * below.
    */
  final case class Pixel(p: Int, depth: Double, color: Seq[Double], u: Double, v: Double, scale: Double)

  /** Twice the area of the triangle a, b, p, in (1/32 pixel)^2: positive when p is on one side of the
    * line from a to b, negative on the other side, and 0 on the line.
    */
  private def side(a: (Long, Long), b: (Long, Long), px: Long, py: Long): Long =
    (b._1 - a._1) * (py - a._2) - (b._2 - a._2) * (px - a._1)

  /** Whether the edge from a to b is a top or a left edge of the triangle whose third vertex is c. A
    * top edge is horizontal, with c below it. A left edge is not horizontal, and the triangle is to
    * the right of it.
    */
  private def topOrLeft(a: (Long, Long), b: (Long, Long), c: (Long, Long)): Boolean =
    if (a._2 == b._2) c._2 > a._2
    else {
      val rightOfA = side(a, b, a._1 + 1, a._2)
      val third    = side(a, b, c._1, c._2)
      (rightOfA > 0) == (third > 0)
    }

  /** Whether p is on the same side of the edge from a to b as c, or on the edge itself when that is a
    * top or a left edge.
    */
  private def within(sideOfP: Long, sideOfC: Long, topLeft: Boolean): Boolean =
    if (sideOfP == 0) topLeft else (sideOfP > 0) == (sideOfC > 0)

  /** The pixels a triangle draws, as y * 320 + x, row by row. The vertices are in 1/32 pixel. */
  def covered(vertices: Seq[(Long, Long)]): Seq[Int] = {
    val Seq(a, b, c) = vertices
    val area         = side(a, b, c._1, c._2)
    val pixels       = ArrayBuffer[Int]()
    if (area == 0) return pixels.toSeq
    val topLeftAb = topOrLeft(a, b, c)
    val topLeftBc = topOrLeft(b, c, a)
    val topLeftCa = topOrLeft(c, a, b)
    for (y <- 0 until Height) {
      for (x <- 0 until Width) {
        val px = 32L * x + 16 // the center of the pixel
        val py = 32L * y + 16
        if (
          within(side(a, b, px, py), area, topLeftAb) &&
          within(side(b, c, px, py), area, topLeftBc) &&
          within(side(c, a, px, py), area, topLeftCa)
        ) pixels += y * Width + x
      }
    }
    pixels.toSeq
  }

  /** The values at the center of pixel `p` of the triangle `t`: the average of the three vertices,
    * weighted by the areas of the three triangles that the center makes with the edges. The texture
    * coordinates are weighted by 1/w too, which makes them perspective-correct.
    */
  def at(t: RasterCases.Triangle, p: Int): Pixel = {
    val Seq(a, b, c) = t.vertices
    val px           = 32L * (p % Width) + 16
    val py           = 32L * (p / Width) + 16
    val area         = side(a, b, c._1, c._2).toDouble
    val weights      = Seq(side(b, c, px, py), side(c, a, px, py), side(a, b, px, py))

    // Divide only once, at the end: then three equal whole numbers give exactly that number. With
    // each weight divided first, a flat depth of 1000 can come out as 999.9999999, which is stored
    // as 999
    def average(values: Seq[Double]): Double =
      (weights(0) * values(0) + weights(1) * values(1) + weights(2) * values(2)) / area

    // How much that average changes one pixel (32 units) to the right, or one pixel down
    def right(values: Seq[Double]): Double =
      -32.0 * ((c._2 - b._2) * values(0) + (a._2 - c._2) * values(1) + (b._2 - a._2) * values(2)) / area
    def down(values: Seq[Double]): Double =
      32.0 * ((c._1 - b._1) * values(0) + (a._1 - c._1) * values(1) + (b._1 - a._1) * values(2)) / area

    val overW = Seq(1 / t.ws(0), 1 / t.ws(1), 1 / t.ws(2))
    val sw    = Seq(0, 1, 2).map(i => t.texels(i)._1 * overW(i))
    val tw    = Seq(0, 1, 2).map(i => t.texels(i)._2 * overW(i))
    val q     = average(overW)
    val u     = average(sw) / q
    val v     = average(tw) / q
    // The slope of u = sw / q is (slope of sw - u * slope of q) / q
    val moves = Seq(
      (right(sw) - u * right(overW)) / q,
      (down(sw) - u * down(overW)) / q,
      (right(tw) - v * right(overW)) / q,
      (down(tw) - v * down(overW)) / q
    )
    Pixel(p, average(t.depths), Seq(0, 1, 2).map(k => average(t.colors.map(_(k)))), u, v, moves.map(math.abs(_)).max)
  }

  /** The level of the texture for a pixel: how many times `scale` can be halved and still be 1 or
    * more, from 0 to 7.
    */
  def level(scale: Double): Int = {
    var level = 0
    var rest  = scale
    while (level < 7 && rest >= 2) {
      rest = rest / 2
      level += 1
    }
    level
  }

  /** The exact mix of the four texels around (u, v) in a level, for one channel. `texel(col, row)`
    * gives the channel of a texel of that level, and `size` is the width of the level.
    */
  def mixed(u: Double, v: Double, level: Int, size: Int, texel: (Int, Int) => Double): Double = {
    // In texels of this level, from the center of the first texel
    val x                          = u / math.pow(2, level) - 0.5
    val y                          = v / math.pow(2, level) - 0.5
    val col                        = math.floor(x).toInt
    val row                        = math.floor(y).toInt
    def at(c: Int, r: Int): Double = texel(Math.floorMod(c, size), Math.floorMod(r, size))
    val above                      = at(col, row) + (x - col) * (at(col + 1, row) - at(col, row))
    val below                      = at(col, row + 1) + (x - col) * (at(col + 1, row + 1) - at(col, row + 1))
    above + (y - row) * (below - above)
  }

  /** One channel of a new color and an old one (0 to 255), blended by the formula of OpenGL. */
  def blended(mode: Int, alpha: Int, now: Int, old: Int): Double =
    mode match {
      case 0 => now
      case 1 => now * (alpha / 255.0) + old * (1 - alpha / 255.0)
      case 2 => math.min(255.0, now.toDouble + old)
      case 3 => now * (old / 255.0)
    }

  /** An exact value as it is stored: rounded down, and kept within 0 to `max`. */
  def stored(value: Double, max: Int): Int = math.floor(math.min(max.toDouble, math.max(0.0, value))).toInt

  /** The pixels whose center lies on the edge from a to b, between the two ends. */
  def onEdge(a: (Long, Long), b: (Long, Long)): Seq[Int] = {
    val pixels = ArrayBuffer[Int]()
    for (y <- 0 until Height) {
      for (x <- 0 until Width) {
        val px = 32L * x + 16
        val py = 32L * y + 16
        // Between the ends: going on to b and going back to a point opposite ways
        val along = (b._1 - px) * (a._1 - px) + (b._2 - py) * (a._2 - py)
        if (side(a, b, px, py) == 0 && along < 0) pixels += y * Width + x
      }
    }
    pixels.toSeq
  }
}

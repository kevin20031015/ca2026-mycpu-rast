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

  /** The exact values at the center of a pixel: `p` is y * 320 + x, `u` and `v` are in texels. */
  final case class Pixel(p: Int, depth: Double, color: Seq[Double], u: Double, v: Double)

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

    val overW = Seq(1 / t.ws(0), 1 / t.ws(1), 1 / t.ws(2))
    val q     = average(overW)
    Pixel(
      p,
      average(t.depths),
      Seq(0, 1, 2).map(k => average(t.colors.map(_(k)))),
      average(Seq(0, 1, 2).map(i => t.texels(i)._1 * overW(i))) / q,
      average(Seq(0, 1, 2).map(i => t.texels(i)._2 * overW(i))) / q
    )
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

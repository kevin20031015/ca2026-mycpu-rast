package mycpu.soc

/** The software model of the rasterizer, bit-exact with [[RasterWalker]] and [[RasterCore]].
  *
  * Milestone 1: triangle setup from vertices in 1/32 pixel, and the coverage of a set-up triangle.
  * Setup works in 64 bits and checks that every value the hardware holds fits in 32.
  *
  * Milestone 2: the z, R, G and B planes, the depth buffer and the depth test, clear, and swap
  * ([[Frame]]).
  *
  * Milestone 3: Gouraud color, interpolated affine in screen space as in the reference: R, G and B
  * planes through the vertex colors ([[colorPlanes]]).
  *
  * Milestone 4: the reciprocal of [[Recip]] ([[recip]]), perspective-correct texture coordinates
  * from the S, T and Q planes ([[texCoord]]), the texture planes of a triangle ([[texPlanes]]), and
  * texturing with the nearest texel.
  *
  * Milestone 5: the level of the texture of each pixel ([[levelAt]]), the mix of four texels
  * ([[texelAt]]), and the blend modes ([[blend]]).
  */
object RasterModel {
  import Rasterizer.{
    Add,
    AllTexels,
    Alpha,
    ChannelMax,
    ColorFracBits,
    ColorPlanes,
    DepthFracBits,
    DepthMax,
    Height,
    Levels,
    LevelStart,
    Multiply,
    Opaque,
    Pixels,
    TexBits,
    TexSize,
    UvFracBits,
    Width
  }

  final case class Edge(e: Long, stepX: Long, stepY: Long)
  final case class Setup(xmin: Int, ymin: Int, xmax: Int, ymax: Int, edges: Seq[Edge])

  /** A plane as the hardware holds it: start value and steps, each a signed 32-bit value. */
  final case class Plane(start: Long, stepX: Long, stepY: Long) {
    require(Seq(start, stepX, stepY).forall(fits32), s"$this does not fit in 32 bits")
  }

  /** One row of the vector file: the vertices as given, and what setup and coverage must give. */
  final case class Vector(id: Int, vertices: Seq[(Long, Long)], setup: Option[Setup], covered: Int)

  /** A coordinate in pixels to 1/32 pixel: the nearest integer, ties away from zero. */
  def quantize(t: Double): Long = math.signum(t).toLong * math.floor(math.abs(t) * 32 + 0.5).toLong

  private def ceilDiv(a: Long, b: Long): Long = -Math.floorDiv(-a, b)

  def fits32(v: Long): Boolean = v >= Int.MinValue && v <= Int.MaxValue

  /** The low 32 bits of `v`, as a signed value. */
  def wrap32(v: Long): Long = v.toInt.toLong

  /** Setup of a triangle (X, Y in 1/32 pixel); None when it is skipped: no area, or no pixel center
    * in the frame.
    */
  def setup(vertices: Seq[(Long, Long)]): Option[Setup] = {
    require(vertices.size == 3)
    val Seq((x0, y0), (x1, y1), (x2, y2)) = vertices
    val d                                 = (x1 - x0) * (y2 - y0) - (y1 - y0) * (x2 - x0)
    if (d == 0) return None
    // Turn the triangle around if needed, so that inside is positive for all three edges
    val v = if (d > 0) vertices else Seq(vertices(2), vertices(1), vertices(0))

    // Scan from the first to the last pixel whose center lies between the outermost vertices. A center
    // is half a pixel, 16/32, from the edge of its pixel
    val xmin = math.max(0L, ceilDiv(v.map(_._1).min - 16, 32)).toInt
    val xmax = math.min(Width - 1L, Math.floorDiv(v.map(_._1).max - 16, 32L)).toInt
    val ymin = math.max(0L, ceilDiv(v.map(_._2).min - 16, 32)).toInt
    val ymax = math.min(Height - 1L, Math.floorDiv(v.map(_._2).max - 16, 32L)).toInt
    if (xmin > xmax || ymin > ymax) return None

    // An edge value is the distance to the edge times a constant, so no division is needed. It is
    // positive inside
    val edges = (0 until 3).map { i =>
      val (xa, ya) = v(i)
      val (xb, yb) = v((i + 1) % 3)
      val (dx, dy) = (xb - xa, yb - ya)
      // A center exactly on an edge counts only for a top or a left edge. The others start 1 lower, so 0
      // becomes -1
      val bias = if (dy < 0 || (dy == 0 && dx > 0)) 0L else -1L
      val e    = dx * (32L * ymin + 16 - ya) - dy * (32L * xmin + 16 - xa) + bias
      Edge(e, -32 * dy, 32 * dx)
    }
    val s = Setup(xmin, ymin, xmax, ymax, edges)
    for ((ed, i) <- edges.zipWithIndex; (name, value) <- Seq("E" -> ed.e, "step_x" -> ed.stepX, "step_y" -> ed.stepY))
      require(fits32(value), s"edge $i: $name = $value does not fit in 32 bits")
    // Every edge value the walker forms fits: an edge is linear, so the two ends of a row bound the
    // values in it. The check goes one step past the last pixel of every row and past the last row,
    // which the walker never forms
    for (ed <- edges; y <- ymin to ymax + 1; x <- Seq(xmin, xmax + 1))
      require(fits32(value(ed, s, x, y)), s"an edge value at ($x,$y) does not fit in 32 bits")
    Some(s)
  }

  // The hardware adds step by step. Here it is multiplied, so a mistake in the adding shows
  private def value(ed: Edge, s: Setup, x: Int, y: Int): Long =
    ed.e + (x - s.xmin).toLong * ed.stepX + (y - s.ymin).toLong * ed.stepY

  /** The pixels of the scan range: 0 when the range is empty. */
  def area(s: Setup): Int = math.max(0, s.xmax - s.xmin + 1) * math.max(0, s.ymax - s.ymin + 1)

  /** The covered pixels, in the order of the scan (row by row from the top left), as y * 320 + x. */
  def coverage(s: Setup): Seq[Int] =
    for {
      y <- s.ymin to s.ymax
      x <- s.xmin to s.xmax
      if s.edges.forall(ed => value(ed, s, x, y) >= 0)
    } yield y * Width + x

  /** The value of a plane at pixel (x, y) as the walker steps it: in 32 bits, with wrap-around. */
  def planeAt(p: Plane, s: Setup, x: Int, y: Int): Long =
    wrap32(p.start + (x - s.xmin).toLong * p.stepX + (y - s.ymin).toLong * p.stepY)

  /** A plane value floored to an integer (dropping `frac` bits) and clamped to 0 to `max`. */
  private def clampOf(v: Long, frac: Int, max: Int): Int = math.min(max.toLong, math.max(0L, v >> frac)).toInt

  /** The depth of a z plane value: floored to an integer, clamped to 0 to 65535. */
  def depthOf(z: Long): Int = clampOf(z, DepthFracBits, DepthMax)

  /** The RGB565 color of R, G and B (0 to 255 each): shifted right by 3, 2 and 3, and packed. */
  def pack(r: Int, g: Int, b: Int): Int = (r >> 3) << 11 | (g >> 2) << 5 | (b >> 3)

  /** The exact value, in floating point, at the center of pixel (`x`, `y`) of the plane through the
    * vertices (in 1/32 pixel) with values `vs`, and the plane's gradients per pixel in x and in y.
    */
  private def exactPlane(vertices: Seq[(Long, Long)], vs: Seq[Double], x: Int, y: Int): (Double, Double, Double) = {
    val Seq((x0, y0), (x1, y1), (x2, y2)) = vertices.map { case (x, y) => (x / 32.0, y / 32.0) }
    val det                               = (x1 - x0) * (y2 - y0) - (y1 - y0) * (x2 - x0)
    val dx                                = ((vs(1) - vs(0)) * (y2 - y0) - (y1 - y0) * (vs(2) - vs(0))) / det
    val dy                                = ((x1 - x0) * (vs(2) - vs(0)) - (vs(1) - vs(0)) * (x2 - x0)) / det
    (vs(0) + dx * (x + 0.5 - x0) + dy * (y + 0.5 - y0), dx, dy)
  }

  /** A plane for test vectors (not the setup of the driver): the plane through the vertices (in
    * 1/32 pixel) with values `vs`, at the first pixel center of the scan range, each value rounded
    * to the nearest 2^-`frac` and wrapped to 32 bits.
    */
  def planeThrough(vertices: Seq[(Long, Long)], vs: Seq[Double], s: Setup, frac: Int): Plane = {
    val (v, dx, dy) = exactPlane(vertices, vs, s.xmin, s.ymin)
    Plane(wrap32(fixed(v, frac)), wrap32(fixed(dx, frac)), wrap32(fixed(dy, frac)))
  }

  /** `v` * 2^`frac`, rounded to the nearest whole number. */
  private def fixed(v: Double, frac: Int): Long = math.round(math.scalb(v, frac))

  /** A z plane through the vertices with depths `zs` (0 to 65535). */
  def zPlane(vertices: Seq[(Long, Long)], zs: Seq[Double], s: Setup): Plane =
    planeThrough(vertices, zs, s, DepthFracBits)

  /** R, G and B planes through the vertices with colors `rgbs` (three channels 0 to 255 each). */
  def colorPlanes(vertices: Seq[(Long, Long)], rgbs: Seq[Seq[Double]], s: Setup): Seq[Plane] =
    (0 until ColorPlanes).map(k => planeThrough(vertices, rgbs.map(_(k)), s, ColorFracBits))

  /** A z plane of one depth over the whole triangle. */
  def flatZ(depth: Int): Plane = Plane(depth.toLong << DepthFracBits, 0, 0)

  /** R, G and B planes of one color over the whole triangle (255 is 255 x 65536). */
  def flatColor(r: Int, g: Int, b: Int): Seq[Plane] = Seq(r, g, b).map(c => Plane(c.toLong << ColorFracBits, 0, 0))

  // ---- Milestone 4: the reciprocal and the texture ----

  /** Entry `i` of the table of first guesses of [[Recip]]: 2^17 / (1 + (i + 0.5)/256), rounded. */
  def recipSeed(i: Int): Long = math.round(131072.0 / (1 + (i + 0.5) / 256))

  /** The result of [[Recip]] for `d` (0 to 2^32 - 1): (y, e), where 1/d is about y / 2^(17 + e). */
  def recip(d: Long): (Long, Int) = {
    var n = d
    if (n == 0) n = 1
    // e is the position of the top 1 bit; m has 23 fraction bits
    val e        = 63 - java.lang.Long.numberOfLeadingZeros(n)
    val norm     = (n << (31 - e)) & 0xffffffffL
    val m        = norm >> 8
    val y0       = recipSeed(((m >> 15) & 0xff).toInt)
    val twoMinus = (1L << 41) - m * y0 // 2 - m * y0, with 40 fraction bits
    val y        = (y0 * twoMinus) >> 40
    (y, e)
  }

  /** A texel coordinate, u from S or v from T, as step 5 of [[RasterCore]] forms it: S / Q *
    * 2^uvShift texels, with 9 fraction bits, wrapped below 128 texels (16 bits). `q` is the Q plane
    * value.
    */
  def texCoord(st: Long, q: Long, uvShift: Int): Int = {
    var d = q
    if (d <= 0) d = 1
    val (y, e) = recip(d)
    val all    = ((BigInt(st) * BigInt(y + 1)) << 23) >> (31 + e - uvShift) // y is rounded down: 1 more
    (all & ((1 << (TexBits + UvFracBits)) - 1)).toInt
  }

  /** The texture planes of a triangle: S (s/w), T (t/w), Q (1/w), and `uvShift`. */
  final case class TexPlanes(s: Plane, t: Plane, q: Plane, uvShift: Int)

  /** Texture planes of all zeros, for a triangle without texture. */
  val NoTex = TexPlanes(Plane(0, 0, 0), Plane(0, 0, 0), Plane(0, 0, 0), 0)

  /** The smallest n with |v| < 2^n. */
  private def bitsOf(v: Double): Int = Math.getExponent(math.abs(v)) + 1

  /** Texture planes for test vectors (not the setup of the driver, but the same steps): the vertices
    * (in 1/32 pixel), their texture coordinates `sts` in texels, and their `ws` (clip-space w).
    *
    * q = 1/w over the smallest 1/w of the three, so q is 1 or more. Q is q * 2^kq, and S, T are
    * s * q * 2^ks, t * q * 2^ks, where kq and ks are the largest that keep every vertex value below
    * 2^30, with ks at most kq. Then S / Q = s / 2^(kq - ks), and uvShift = kq - ks.
    *
    * With `filter`, the steps, rounded to whole numbers, must fit in 32 bits too. This matters in a
    * thin triangle, where a value changes by more in one pixel than from vertex to vertex. Stepping
    * may wrap around, but the level of the texture ([[levelAt]]) needs the true step. Without the
    * filter the level is always 0, and a smaller scale would only make the coordinates less exact.
    */
  def texPlanes(
      vertices: Seq[(Long, Long)],
      sts: Seq[(Double, Double)],
      ws: Seq[Double],
      s: Setup,
      filter: Boolean
  ): TexPlanes = {
    val qs       = new Array[Double](3)
    val ss       = new Array[Double](3)
    val ts       = new Array[Double](3)
    var smallest = 1.0 / ws(0)
    for (i <- 0 until 3) {
      smallest = math.min(smallest, 1.0 / ws(i))
    }
    for (i <- 0 until 3) {
      qs(i) = (1.0 / ws(i)) / smallest
      ss(i) = sts(i)._1 * qs(i)
      ts(i) = sts(i)._2 * qs(i)
    }
    // The largest scale for the plane with the vertex values `vs`
    def scaleOf(vs: Seq[Double]): Int = {
      var k = 30 - vs.map(bitsOf(_)).max
      if (filter) {
        val (_, stepX, stepY) = exactPlane(vertices, vs, s.xmin, s.ymin)
        while (!fits32(fixed(stepX, k)) || !fits32(fixed(stepY, k))) {
          k -= 1
        }
      }
      k
    }
    val kq = scaleOf(qs.toSeq)
    val ks = math.min(kq, math.min(scaleOf(ss.toSeq), scaleOf(ts.toSeq)))
    require(kq - ks <= 31, s"texture coordinates $sts too large")
    TexPlanes(
      planeThrough(vertices, ss.toSeq, s, ks),
      planeThrough(vertices, ts.toSeq, s, ks),
      planeThrough(vertices, qs.toSeq, s, kq),
      kq - ks
    )
  }

  /** Texturing: a texel channel times a Gouraud channel, over 255, rounded down. */
  def modulate(texel: Int, color: Int): Int = texel * color / 255

  /** The R, G and B of a texel, 0xRRGGBB. */
  def channels(texel: Int): Seq[Int] = Seq((texel >> 16) & 0xff, (texel >> 8) & 0xff, texel & 0xff)

  /** One channel of a new color and the old one, by the blend mode ([[Rasterizer.Opaque]] and on). */
  def blend(mode: Int, alpha: Int, now: Int, old: Int): Int =
    if (mode == Alpha) now * alpha / 255 + old * (255 - alpha) / 255
    else if (mode == Add) math.min(ChannelMax, now + old)
    else if (mode == Multiply) now * old / 255
    else now

  /** A triangle to draw, with its planes and its per-triangle state ([[RasterDraw]]). */
  final case class Draw(
      setup: Setup,
      z: Plane,
      color: Seq[Plane],
      mode: Int = Opaque,
      zTest: Boolean = true,
      zWrite: Boolean = true,
      tex: TexPlanes = NoTex,
      texture: Boolean = false,
      filter: Boolean = false,
      alpha: Int = ChannelMax
  )

  /** Setup of a whole triangle, from its vertices and the values at each; None when it is skipped. */
  def drawOf(t: RasterCases.Triangle): Option[Draw] =
    setup(t.vertices).map { s =>
      Draw(
        s,
        zPlane(t.vertices, t.depths, s),
        colorPlanes(t.vertices, t.colors, s),
        t.mode,
        t.zTest,
        t.zWrite,
        texPlanes(t.vertices, t.texels, t.ws, s, t.filter),
        t.texture,
        t.filter,
        t.alpha
      )
    }

  /** The depth of the pixel (x, y) of `d`, 0 to 65535. */
  def depthAt(d: Draw, x: Int, y: Int): Int = depthOf(planeAt(d.z, d.setup, x, y))

  /** The Gouraud color of the pixel (x, y) of `d`: R, G and B, 0 to 255 each. */
  def gouraudAt(d: Draw, x: Int, y: Int): Seq[Int] =
    d.color.map(plane => clampOf(planeAt(plane, d.setup, x, y), ColorFracBits, ChannelMax))

  /** The texel coordinates (u, v) of the pixel (x, y) of `d`, with 9 fraction bits, 0 to 128. */
  def uvAt(d: Draw, x: Int, y: Int): (Int, Int) = {
    val q = planeAt(d.tex.q, d.setup, x, y)
    val u = texCoord(planeAt(d.tex.s, d.setup, x, y), q, d.tex.uvShift)
    val v = texCoord(planeAt(d.tex.t, d.setup, x, y), q, d.tex.uvShift)
    (u, v)
  }

  /** The level of the texture for the pixel (x, y) of `d`: 0 without the filter. With it, the largest
    * l from 0 to 7 for which one pixel to the right or down moves u or v by 2^l texels or more.
    */
  def levelAt(d: Draw, x: Int, y: Int): Int = {
    if (!d.filter) return 0
    val q = planeAt(d.tex.q, d.setup, x, y)

    // The slope of st / Q, times Q^2
    def slope(st: Plane, step: Long, qStep: Long): BigInt =
      (BigInt(step) * BigInt(q) - BigInt(planeAt(st, d.setup, x, y)) * BigInt(qStep)).abs

    val (s, t) = (d.tex.s, d.tex.t)
    val most   = Seq(
      slope(s, s.stepX, d.tex.q.stepX),
      slope(s, s.stepY, d.tex.q.stepY),
      slope(t, t.stepX, d.tex.q.stepX),
      slope(t, t.stepY, d.tex.q.stepY)
    ).max << d.tex.uvShift
    var level = 0
    while (level < Levels - 1 && most >= ((BigInt(q) * BigInt(q)) << (level + 1))) {
      level += 1
    }
    level
  }

  /** The R, G and B that `texture` (all levels, by texel index) gives at (u, v), which have 9 fraction
    * bits: the texel they fall in, or, with the filter, the mix of the four texels around them.
    */
  def texelAt(texture: Array[Int], level: Int, u: Int, v: Int, filter: Boolean): Seq[Int] = {
    val size                      = TexSize >> level
    def texel(row: Int, col: Int) = channels(texture(LevelStart(level) + (row % size) * size + col % size))
    val one                       = 1 << UvFracBits
    if (!filter) return texel(v / one, u / one)
    // Half a texel back, in the texels of the level; one size of the level more keeps it above 0
    val uFrom                     = (u >> level) - one / 2 + size * one
    val vFrom                     = (v >> level) - one / 2 + size * one
    val (col, row)                = (uFrom / one, vFrom / one)
    val (toRight, toBelow)        = (uFrom % one, vFrom % one)
    val (topLeft, topRight)       = (texel(row, col), texel(row, col + 1))
    val (bottomLeft, bottomRight) = (texel(row + 1, col), texel(row + 1, col + 1))
    for (k <- 0 until ColorPlanes) yield {
      val top    = topLeft(k) * (one - toRight) + topRight(k) * toRight
      val bottom = bottomLeft(k) * (one - toRight) + bottomRight(k) * toRight
      (top * (one - toBelow) + bottom * toBelow) / (one * one)
    }
  }

  /** A clear ([[RasterClear]]). */
  final case class Clear(color: Boolean, depth: Boolean, colorValue: Int = 0, depthValue: Int = DepthMax)

  /** The buffers of [[RasterCore]]: two color buffers, of which `front` is shown, one depth buffer,
    * the texture (every level, by texel index, as 0xRRGGBB) and the count of swaps. A
    * buffer that the hardware has not cleared holds unknown words; the model starts them at 0, so
    * compare only what a clear has written, and draw with texels that have been written.
    */
  final class Frame {
    val color      = Array.fill(2, Pixels)(0)
    val depth      = Array.fill(Pixels)(0)
    val texture    = Array.fill(AllTexels)(0)
    var front      = 0
    var frameCount = 0L
    def back: Int  = 1 - front

    /** The R, G and B of the pixel (x, y) of `d`, before blending. */
    def shadeAt(d: Draw, x: Int, y: Int): Seq[Int] = {
      val gouraud = gouraudAt(d, x, y)
      if (!d.texture) return gouraud
      val (u, v) = uvAt(d, x, y)
      val texel  = texelAt(texture, levelAt(d, x, y), u, v, d.filter)
      for (k <- 0 until ColorPlanes) yield modulate(texel(k), gouraud(k))
    }

    /** The RGB565 color that pixel `p` gets when the R, G and B of `now` are blended with what is
      * there. The stored color has 5, 6 and 5 bits; the low bits of 8 repeat the high ones.
      */
    def blendAt(d: Draw, p: Int, now: Seq[Int]): Int = {
      val stored    = color(back)(p)
      val (r, g, b) = (stored >> 11, (stored >> 5) & 63, stored & 31)
      val old       = Seq(r << 3 | r >> 2, g << 2 | g >> 4, b << 3 | b >> 2)
      pack(
        blend(d.mode, d.alpha, now(0), old(0)),
        blend(d.mode, d.alpha, now(1), old(1)),
        blend(d.mode, d.alpha, now(2), old(2))
      )
    }

    def draw(d: Draw): Unit =
      for (p <- coverage(d.setup)) {
        val (x, y) = (p % Width, p / Width)
        val z      = depthAt(d, x, y)
        val pass   = !d.zTest || (if (d.mode == Opaque) z < depth(p) else z <= depth(p))
        if (pass) {
          color(back)(p) = blendAt(d, p, shadeAt(d, x, y))
          if (d.zWrite && d.mode == Opaque) depth(p) = z
        }
      }

    /** A texel write; an index past the last texel writes nothing. */
    def texel(index: Int, rgb: Int): Unit =
      if (index < AllTexels) texture(index) = rgb

    def clear(c: Clear): Unit = {
      if (c.color) java.util.Arrays.fill(color(back), c.colorValue)
      if (c.depth) java.util.Arrays.fill(depth, c.depthValue)
    }

    def swap(): Unit = {
      front = back
      frameCount += 1
    }
  }

  /** The vector file: comma-separated decimal integers, a header line, empty fields kept. */
  def loadVectors(resource: String): Seq[Vector] = {
    val stream = getClass.getResourceAsStream(resource)
    require(stream != null, s"no resource $resource")
    val lines =
      try scala.io.Source.fromInputStream(stream).getLines().toList
      finally stream.close()
    val header = lines.head.split(",", -1).map(_.trim).zipWithIndex.toMap
    lines.tail.filter(_.trim.nonEmpty).map { line =>
      val f              = line.split(",", -1).map(_.trim)
      def int(n: String) = f(header(n)).toLong
      val vertices       = (0 until 3).map(k => (int(s"X${k}_q5"), int(s"Y${k}_q5")))
      val setup          =
        if (int("valid") == 0) None
        else
          Some(
            Setup(
              int("xmin").toInt,
              int("ymin").toInt,
              int("xmax").toInt,
              int("ymax").toInt,
              (0 until 3).map(k => Edge(int(s"E$k"), int(s"step_x$k"), int(s"step_y$k")))
            )
          )
      Vector(int("id").toInt, vertices, setup, int("covered").toInt)
    }
  }
}

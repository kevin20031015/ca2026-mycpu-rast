package mycpu.soc

import scala.collection.mutable.ArrayBuffer

/** The triangles of the rasterizer tests, given by their vertices.
  *
  * Two tests use the same lists: [[RasterizerSpec]] compares the hardware with [[RasterModel]], and
  * [[RasterOracleSpec]] compares the model with [[RasterOracle]].
  */
object RasterCases {
  import Rasterizer.{ChannelMax, DepthMax, Height, Opaque, Width}

  /** A triangle before setup: the three vertices, the values at each vertex, and the settings.
    *
    *   - vertices: x and y in 1/32 pixel
    *   - depths: 0 (nearest) to 65535
    *   - colors: R, G and B, 0 to 255
    *   - texels: the texture coordinates, in texels
    *   - ws: w of clip space, the distance from the camera
    *   - mode and alpha: the blend mode, and how much of the new color mode 1 takes, 0 to 255
    *   - filter: choose a level of the texture for each pixel, and mix four texels
    */
  final case class Triangle(
      vertices: Seq[(Long, Long)],
      depths: Seq[Double],
      colors: Seq[Seq[Double]],
      texels: Seq[(Double, Double)] = Seq.fill(3)((0.0, 0.0)),
      ws: Seq[Double] = Seq.fill(3)(1.0),
      mode: Int = Opaque,
      zTest: Boolean = true,
      zWrite: Boolean = true,
      texture: Boolean = false,
      filter: Boolean = false,
      alpha: Int = ChannelMax
  )

  val Red   = Seq(255.0, 0.0, 0.0)
  val Green = Seq(0.0, 255.0, 0.0)
  val Blue  = Seq(0.0, 0.0, 255.0)
  val White = Seq(255.0, 255.0, 255.0)

  /** The point (x, y) in whole pixels, as a vertex in 1/32 pixel. */
  def corner(x: Int, y: Int): (Long, Long) = (x * 32L, y * 32L)

  /** A triangle of one depth and one color. */
  def flat(vertices: Seq[(Long, Long)], depth: Double, color: Seq[Double]): Triangle =
    Triangle(vertices, Seq.fill(3)(depth), Seq.fill(3)(color))

  // ---- Directed cases: coverage, depth and color ----

  /** The two halves of the square x, y = 10 to 49. They share the diagonal, which runs through the
    * centers of 40 pixels. They are IDs 1 and 2 of the vector file.
    */
  val UpperLeft  = Seq(corner(10, 10), corner(50, 10), corner(10, 50))
  val LowerRight = Seq(corner(50, 10), corner(50, 50), corner(10, 50))

  /** The upper left half of the screen. */
  val HalfScreen = Seq(corner(0, 0), corner(Width, 0), corner(0, Height))

  val Near = flat(UpperLeft, 1000, Red)
  val Far  = flat(HalfScreen, 50000, Green)

  /** A thin triangle between the pixel centers: its scan range is not empty, but it covers nothing. */
  val Sliver = flat(
    Seq((20.0, 20.5), (23.0, 23.5), (20.1, 20.5)).map { case (x, y) =>
      (RasterModel.quantize(x), RasterModel.quantize(y))
    },
    0,
    White
  )

  /** A triangle that starts at (49,49), the last pixel of [[LowerRight]]. */
  val FromLastPixel = Seq(corner(49, 49), corner(60, 49), corner(49, 60))

  /** A sloped depth, which crosses the depth 1000 of [[Near]]. */
  val Crossing = Triangle(UpperLeft, Seq(0.0, 2000.0, 2000.0), Seq.fill(3)(Red))

  /** Colors that go below 0 and above 255 inside the triangle. */
  val ColorsOutOfRange = Triangle(
    UpperLeft,
    Seq.fill(3)(500.0),
    Seq(Seq(-60.0, 300.0, 128.0), Seq(300.0, 128.0, -60.0), Seq(128.0, -60.0, 300.0))
  )

  /** Flat colors, side by side, and the RGB565 color each must give, worked out by hand. */
  val FlatColors = Seq(
    Seq(0.0, 0.0, 0.0)       -> 0x0000,
    Seq(255.0, 255.0, 255.0) -> 0xffff,
    Seq(255.0, 0.0, 0.0)     -> 0xf800,
    Seq(0.0, 255.0, 0.0)     -> 0x07e0,
    Seq(0.0, 0.0, 255.0)     -> 0x001f,
    Seq(7.0, 3.0, 7.0)       -> 0x0000,
    Seq(8.0, 4.0, 8.0)       -> 0x0821,
    Seq(128.0, 64.0, 200.0)  -> 0x8219
  ).zipWithIndex.map { case ((color, rgb565), k) =>
    (flat(Seq(corner(40 * k + 2, 2), corner(40 * k + 38, 2), corner(40 * k + 2, 38)), 500, color), rgb565)
  }

  /** The whole screen in two triangles that share the diagonal, with red, green, blue and white
    * corners.
    */
  val ScreenGradient = Seq(
    Triangle(Seq(corner(0, 0), corner(Width, 0), corner(0, Height)), Seq.fill(3)(500.0), Seq(Red, Green, Blue)),
    Triangle(
      Seq(corner(Width, 0), corner(Width, Height), corner(0, Height)),
      Seq.fill(3)(500.0),
      Seq(Green, White, Blue)
    )
  )

  /** Every channel gets darker to the right and downward. */
  val NegativeSlopes = Triangle(
    Seq(corner(20, 20), corner(200, 20), corner(20, 200)),
    Seq.fill(3)(500.0),
    Seq(Seq(250.0, 240.0, 230.0), Seq(10.0, 5.0, 0.0), Seq(0.0, 10.0, 20.0))
  )

  /** Black to white across three rows: the color changes a lot from one row to the next. */
  val SteepColors = Triangle(
    Seq(corner(5, 5), corner(300, 6), corner(5, 8)),
    Seq.fill(3)(500.0),
    Seq(Seq(0.0, 0.0, 0.0), Seq(128.0, 128.0, 128.0), Seq(255.0, 255.0, 255.0))
  )

  // ---- Directed cases: texturing ----

  /** The whole screen in two triangles, with the texture coordinates u and v given as functions of
    * the position in pixels, and no perspective.
    */
  def textured(u: Double => Double, v: Double => Double): Seq[Triangle] =
    Seq(Seq((0, 0), (0, Height), (Width, 0)), Seq((Width, 0), (0, Height), (Width, Height))).map { points =>
      Triangle(
        points.map { case (x, y) => corner(x, y) },
        Seq.fill(3)(500.0),
        Seq.fill(3)(White),
        texels = points.map { case (x, y) => (u(x), v(y)) },
        texture = true
      )
    }

  /** One texel per pixel: u is below 0 on the left, and v is 300 to 540. */
  def uShift(x: Double): Double = x - 200
  def vShift(y: Double): Double = y + 300

  /** Two texels per pixel to the left, and half a texel per row. */
  def uBack(x: Double): Double = -2 * x + 0.3
  def vHalf(y: Double): Double = y / 2 + 0.1

  val WrapShift = textured(uShift, vShift)
  val WrapBack  = textured(uBack, vHalf)

  /** A four-sided floor in two triangles, seen at a slant: the near edge at the bottom, with w = 1,
    * the far edge higher up, with w = `far`, and `size` texels each way. The corners go around.
    */
  def floor(corners: Seq[(Long, Long)], far: Double, size: Double): Seq[Triangle] = {
    val texels = Seq((0.0, 0.0), (size, 0.0), (size, size), (0.0, size))
    val ws     = Seq(1.0, 1.0, far, far)
    Seq(Seq(0, 1, 2), Seq(0, 2, 3)).map { half =>
      Triangle(
        half.map(corners(_)),
        Seq.fill(3)(500.0),
        Seq.fill(3)(White),
        half.map(texels(_)),
        half.map(ws(_)),
        texture = true
      )
    }
  }

  /** The far edge at w = 6, and 4 x 4 repeats of the texture. */
  val Floor = floor(Seq(corner(10, 230), corner(310, 230), corner(250, 40), corner(70, 40)), 6, 512)

  /** Over the whole screen, from w = 1 to w = 1024: the ratio of the far plane to the near plane of
    * GLQuake (4096 and 4).
    */
  val DeepFloor =
    floor(Seq(corner(0, Height), corner(Width, Height), corner(Width, 0), corner(0, 0)), 1024, 300)

  /** A color gradient and a texture in perspective. */
  val ShadedTexture = Triangle(
    Seq(corner(10, 50), corner(10, 230), corner(300, 50)),
    Seq.fill(3)(500.0),
    Seq(Seq(255.0, 0.0, 30.0), Seq(0.0, 255.0, 200.0), Seq(128.0, 128.0, 255.0)),
    Seq((0.0, 0.0), (0.0, 180.0), (290.0, 0.0)),
    Seq(1.0, 2.0, 3.0),
    texture = true
  )

  // ---- Directed cases: the levels of the texture, filtering and blending ----

  /** The square of `size` pixels with the top left corner at (x, y), in two triangles, with the texel
    * coordinates given for a point (dx, dy) pixels to the right of and below that corner.
    */
  def picture(x: Int, y: Int, size: Int)(uv: (Double, Double) => (Double, Double)): Seq[Triangle] =
    Seq(Seq((0, 0), (0, size), (size, 0)), Seq((size, 0), (0, size), (size, size))).map { points =>
      Triangle(
        points.map { case (dx, dy) => corner(x + dx, y + dy) },
        Seq.fill(3)(500.0),
        Seq.fill(3)(White),
        texels = points.map { case (dx, dy) => uv(dx, dy) },
        texture = true,
        filter = true
      )
    }

  /** Texels per pixel, and the level each must take: level l from 2^l texels on, and 7 at most. */
  val LevelScales = Seq(
    0.25   -> 0,
    1.0    -> 0,
    1.9375 -> 0,
    2.0    -> 1,
    3.9375 -> 1,
    4.0    -> 2,
    7.9375 -> 2,
    8.0    -> 3,
    16.0   -> 4,
    31.5   -> 4,
    32.0   -> 5,
    64.0   -> 6,
    127.0  -> 6,
    128.0  -> 7,
    500.0  -> 7
  )

  /** One small picture for each scale (columns), and for each way the scale can show (rows): u to the
    * right, u downward, v to the right, v downward. The other direction moves by a quarter of a texel.
    * Each comes with its level.
    */
  val LevelPictures: Seq[(Seq[Triangle], Int)] =
    for (((scale, level), k) <- LevelScales.zipWithIndex; way <- 0 until 4) yield {
      val triangles = picture(4 + 20 * k, 4 + 20 * way, 16) { (dx, dy) =>
        way match {
          case 0 => (scale * dx, dy / 4)
          case 1 => (scale * dy, dx / 4)
          case 2 => (dy / 4, scale * dx)
          case 3 => (dx / 4, scale * dy)
        }
      }
      (triangles, level)
    }

  /** Each level of the texture, drawn at its own size: one pixel shows exactly one texel. Level 0 is at
    * the top left, and the others follow to the right.
    */
  val LevelCorners = Seq((0, 0), (130, 0), (196, 0), (230, 0), (248, 0), (258, 0), (264, 0), (268, 0))

  val EveryTexel: Seq[Seq[Triangle]] =
    for (((x, y), level) <- LevelCorners.zipWithIndex) yield {
      val scale = 1 << level
      picture(x, y, 128 / scale)((dx, dy) => (scale * dx, scale * dy))
    }

  /** The floors again, with the filter. */
  val FilteredFloor     = Floor.map(_.copy(filter = true))
  val FilteredDeepFloor = DeepFloor.map(_.copy(filter = true))

  /** A thin triangle with the nearest texel. Its S, T and Q change by more in one pixel than from
    * vertex to vertex. Scaled down until those steps fit in 32 bits, its coordinates would be up to
    * 0.39 texels off; without the filter the steps need not fit ([[RasterModel.texPlanes]]).
    */
  val ThinNearest = Triangle(
    Seq((8, 37), (251, 136), (187, 110)).map { case (x, y) => (32L * x + 16, 32L * y + 16) },
    Seq.fill(3)(500.0),
    Seq.fill(3)(White),
    Seq((256.0, 200.0), (256.0, 100.0), (100.0, 256.0)),
    Seq(256.0, 1.0, 1024.0),
    texture = true
  )

  /** A filtered triangle whose Q changes by 4 from row to row, which comes out as 3.999999999999999 in
    * floating point. Times 2^29 that is just below 2^31, but it rounds up to 2^31, which does not fit
    * in 32 bits: the hardware would see -2^31, and take level 6 at a pixel of level 7.
    */
  val StepRoundsUp = Triangle(
    Seq((456L, 624L), (968L, 624L), (584L, 628L)),
    Seq.fill(3)(500.0),
    Seq.fill(3)(White),
    Seq((0.0, 16.0), (32.0, 128.0), (16.0, 16.0)),
    Seq(5.0, 3.0, 3.0),
    texture = true,
    filter = true
  )

  /** Every directed case, with its name. */
  val Directed: Seq[(String, Seq[Triangle])] = Seq(
    "a near and a far triangle"        -> Seq(Near, Far),
    "a sliver between pixel centers"   -> Seq(Sliver),
    "a shared edge"                    -> Seq(flat(UpperLeft, 1000, Red), flat(LowerRight, 1000, Blue)),
    "a start on the last pixel"        -> Seq(flat(LowerRight, 1000, Red), flat(FromLastPixel, 1000, Blue)),
    "depth ties, nearer and farther"   -> Seq(1000, 500, 60000).map(flat(UpperLeft, _, Red)),
    "crossing depths"                  -> Seq(Crossing),
    "colors out of range"              -> Seq(ColorsOutOfRange),
    "flat colors"                      -> FlatColors.map(_._1),
    "a gradient over the whole screen" -> ScreenGradient,
    "negative slopes"                  -> Seq(NegativeSlopes),
    "steep colors"                     -> Seq(SteepColors),
    "texture wrapping, 1 per pixel"    -> WrapShift,
    "texture wrapping, 2 per pixel"    -> WrapBack,
    "a floor in perspective"           -> Floor,
    "a floor from near to far"         -> DeepFloor,
    "a shaded texture"                 -> Seq(ShadedTexture),
    "the scales of the levels"         -> LevelPictures.flatMap(_._1),
    "each level at its own size"       -> EveryTexel.flatten,
    "a filtered floor"                 -> FilteredFloor,
    "a filtered floor, near to far"    -> FilteredDeepFloor,
    "a thin triangle, nearest texel"   -> Seq(ThinNearest),
    "a step that rounds up to 2^31"    -> Seq(StepRoundsUp)
  )

  // ---- Random cases ----

  /** Random triangles from seed 1, until `count` of them have a scan range. The others have no area
    * or contain no pixel center of the screen. They are in the list too: they must cover nothing.
    */
  def random(count: Int): Seq[Triangle] = {
    val rng   = new scala.util.Random(1)
    val all   = ArrayBuffer[Triangle]()
    var drawn = 0
    while (drawn < count) {
      val cx                = rng.between(-40.0, Width + 40.0)
      val cy                = rng.between(-40.0, Height + 40.0)
      def near(c: Double)   = RasterModel.quantize(c + rng.between(-48.0, 48.0))
      def chance(p: Double) = rng.nextDouble() < p
      val t                 = Triangle(
        Seq.fill(3)((near(cx), near(cy))),
        Seq.fill(3)(rng.between(0.0, DepthMax.toDouble)),
        Seq.fill(3)(Seq.fill(3)(rng.between(0.0, ChannelMax + 1.0))),
        Seq.fill(3)((rng.between(-300.0, 300.0), rng.between(-300.0, 300.0))),
        Seq.fill(3)(rng.between(1.0, 20.0)),
        mode = rng.nextInt(4),
        zTest = chance(0.9),
        zWrite = chance(0.9),
        texture = chance(0.8),
        filter = chance(0.7),
        alpha = rng.nextInt(ChannelMax + 1)
      )
      all += t
      if (RasterModel.setup(t.vertices).isDefined) drawn += 1
    }
    all.toSeq
  }

  /** Thin triangles from seed 4: long, and mostly less than a pixel wide, with a texture that changes a
    * lot from one side to the other. `count` of them have a scan range.
    */
  def thin(count: Int): Seq[Triangle] = {
    val rng = new scala.util.Random(4)
    val all = ArrayBuffer[Triangle]()
    while (all.size < count) {
      def point(): (Long, Long) = (rng.between(0L, Width * 32L), rng.between(0L, Height * 32L))
      val a                     = point()
      val b                     = point()
      // The third vertex: a point on the edge from a to b, moved by up to 12/32 pixel in x and y
      val along = rng.nextDouble()
      val cx    = (a._1 + (b._1 - a._1) * along).toLong + rng.between(-12, 13)
      val cy    = (a._2 + (b._2 - a._2) * along).toLong + rng.between(-12, 13)
      val t     = Triangle(
        Seq(a, b, (cx, cy)),
        Seq.fill(3)(rng.between(0.0, DepthMax.toDouble)),
        Seq.fill(3)(Seq.fill(3)(rng.between(0.0, ChannelMax + 1.0))),
        Seq.fill(3)((rng.between(-300.0, 300.0), rng.between(-300.0, 300.0))),
        Seq.fill(3)(rng.between(1.0, 20.0)),
        texture = true,
        filter = true
      )
      if (RasterModel.setup(t.vertices).isDefined) all += t
    }
    all.toSeq
  }

  /** Two triangles that share the edge from `a` to `b`, with the third vertices `c` and `d` on
    * opposite sides of it.
    */
  final case class Pair(a: (Long, Long), b: (Long, Long), c: (Long, Long), d: (Long, Long))

  /** Random pairs from seed 2. A random edge almost never runs through a pixel center, and those
    * pixels are the ones that could be drawn twice or not at all. So in every second pair the shared
    * edge starts at a pixel center and takes 5 to 20 equal steps of 0 to 3 whole pixels in x and y,
    * and each step lands on a pixel center.
    */
  def pairs(count: Int): Seq[Pair] = {
    val rng = new scala.util.Random(2)
    val all = ArrayBuffer[Pair]()

    // Positive on one side of the line from a to b, negative on the other, 0 on it
    def side(a: (Long, Long), b: (Long, Long), p: (Long, Long)): Long =
      (b._1 - a._1) * (p._2 - a._2) - (b._2 - a._2) * (p._1 - a._1)

    while (all.size < count) {
      val cx                    = rng.nextInt(Width)
      val cy                    = rng.nextInt(Height)
      def point(): (Long, Long) = (cx * 32L + rng.between(-1536L, 1536L), cy * 32L + rng.between(-1536L, 1536L))
      val throughCenters        = all.size % 2 == 1
      val steps                 = rng.between(5, 21)
      val dx                    = rng.between(-3, 4)
      val dy                    = rng.between(-3, 4)
      val a                     = if (throughCenters) (cx * 32L + 16, cy * 32L + 16) else point()
      val b                     = if (throughCenters) (a._1 + 32L * dx * steps, a._2 + 32L * dy * steps) else point()
      val c                     = point()
      val d                     = point()
      val sideOfC               = side(a, b, c)
      val sideOfD               = side(a, b, d)
      if ((sideOfC > 0 && sideOfD < 0) || (sideOfC < 0 && sideOfD > 0)) all += Pair(a, b, c, d)
    }
    all.toSeq
  }
}

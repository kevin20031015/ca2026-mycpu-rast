package mycpu.soc

/** The software model of the rasterizer, bit-exact with [[RasterWalker]].
  *
  * Milestone 1: triangle setup from vertices in 1/32 pixel, and the coverage of a set-up triangle.
  * Setup works in 64 bits and checks that every value the hardware holds fits in 32.
  */
object RasterModel {
  import Rasterizer.{Height, Width}

  final case class Edge(e: Long, stepX: Long, stepY: Long)
  final case class Setup(xmin: Int, ymin: Int, xmax: Int, ymax: Int, edges: Seq[Edge])

  /** One row of the vector file: the vertices as given, and what setup and coverage must give. */
  final case class Vector(id: Int, vertices: Seq[(Long, Long)], setup: Option[Setup], covered: Int)

  /** A coordinate in pixels to 1/32 pixel: the nearest integer, ties away from zero. */
  def quantize(t: Double): Long = math.signum(t).toLong * math.floor(math.abs(t) * 32 + 0.5).toLong

  private def ceilDiv(a: Long, b: Long): Long = -Math.floorDiv(-a, b)

  def fits32(v: Long): Boolean = v >= Int.MinValue && v <= Int.MaxValue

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

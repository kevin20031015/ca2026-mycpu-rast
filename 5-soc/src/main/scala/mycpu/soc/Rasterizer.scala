package mycpu.soc

import chisel3._
import chisel3.util._

/** Numbers shared by the hardware, its tests and the driver. */
object Rasterizer {

  /** The screen: 320 x 240 pixels, (0,0) at the top left, x to the right, y down. */
  val Width  = 320
  val Height = 240
  val Pixels = Width * Height

  /** Bits of a pixel coordinate (0 to 319, or 0 to 239). */
  val CoordBits = 9

  /** Bits of an edge value and its steps (signed). */
  val EdgeBits = 32

  /** A triangle has three edges: 0->1, 1->2, 2->0. */
  val Edges = 3

  /** Bits of a plane value and its steps (signed). Depth has 12 fraction bits, R, G and B 16. */
  val PlaneBits     = 32
  val DepthFracBits = 12
  val ColorFracBits = 16
}

/** One edge function: its value at the first pixel, and how much it changes per pixel to the right
  * (`stepX`) and per row down (`stepY`).
  */
class RasterEdge extends Bundle {
  val e     = SInt(Rasterizer.EdgeBits.W)
  val stepX = SInt(Rasterizer.EdgeBits.W)
  val stepY = SInt(Rasterizer.EdgeBits.W)
}

/** One value that changes across the triangle (depth, R, G or B): its value at the first pixel, and
  * how much it changes per pixel to the right and per row down.
  */
class RasterPlane extends Bundle {
  val start = SInt(Rasterizer.PlaneBits.W)
  val stepX = SInt(Rasterizer.PlaneBits.W)
  val stepY = SInt(Rasterizer.PlaneBits.W)
}

/** A triangle after setup: the box of pixels to scan (both ends included), the three edges, the
  * depth plane, and the R, G and B planes.
  */
class RasterSetup extends Bundle {
  val xmin  = UInt(Rasterizer.CoordBits.W)
  val ymin  = UInt(Rasterizer.CoordBits.W)
  val xmax  = UInt(Rasterizer.CoordBits.W)
  val ymax  = UInt(Rasterizer.CoordBits.W)
  val edge  = Vec(3, new RasterEdge)
  val z     = new RasterPlane
  val color = Vec(3, new RasterPlane) // R, G, B
}

/** A pixel inside the triangle, with its depth and its R, G and B values (still with fractions). */
class RasterFragment extends Bundle {
  val x     = UInt(Rasterizer.CoordBits.W)
  val y     = UInt(Rasterizer.CoordBits.W)
  val z     = SInt(Rasterizer.PlaneBits.W)
  val color = Vec(3, SInt(Rasterizer.PlaneBits.W)) // R, G, B
}

/** Milestone 1: the walker. It scans the box of one triangle, one pixel per cycle.
  *
  * It goes row by row from the top left. A pixel is inside the triangle when all three edge values
  * are 0 or more (setup has already added the top-left bias). Only pixels inside go out on `frag`.
  *
  * Moving one pixel right adds `stepX` to every value. Moving to the next row starts again from the
  * first pixel of the row above and adds `stepY`. If `frag` is not taken, everything holds.
  */
class RasterWalker extends Module {
  val io = IO(new Bundle {
    val setup = Flipped(Decoupled(new RasterSetup))
    val frag  = Decoupled(new RasterFragment)
    val busy  = Output(Bool())
  })

  val busy = RegInit(false.B)

  // The triangle being scanned
  val tri = Reg(new RasterSetup)

  // The pixel being looked at
  val x = Reg(UInt(Rasterizer.CoordBits.W))
  val y = Reg(UInt(Rasterizer.CoordBits.W))

  // The values at this pixel: three edges, the depth, and R, G, B
  val e   = Reg(Vec(3, SInt(Rasterizer.EdgeBits.W)))
  val z   = Reg(SInt(Rasterizer.PlaneBits.W))
  val rgb = Reg(Vec(3, SInt(Rasterizer.PlaneBits.W)))

  // The same values at the first pixel of this row, to start the next row from
  val eRow   = Reg(Vec(3, SInt(Rasterizer.EdgeBits.W)))
  val zRow   = Reg(SInt(Rasterizer.PlaneBits.W))
  val rgbRow = Reg(Vec(3, SInt(Rasterizer.PlaneBits.W)))

  val inside = e(0) >= 0.S && e(1) >= 0.S && e(2) >= 0.S

  io.setup.ready     := !busy
  io.frag.valid      := busy && inside
  io.frag.bits.x     := x
  io.frag.bits.y     := y
  io.frag.bits.z     := z
  io.frag.bits.color := rgb
  io.busy            := busy

  // This pixel is done when it is outside, or when it is inside and taken
  val done = busy && (!inside || io.frag.ready)

  // `+` keeps 32 bits. The edges always fit. A plane value may wrap around outside the triangle, but
  // inside it is right again.
  when(io.setup.fire) {
    // A new triangle: start at its top left pixel
    val s = io.setup.bits
    tri := s
    x   := s.xmin
    y   := s.ymin
    for (i <- 0 until 3) {
      e(i)    := s.edge(i).e
      eRow(i) := s.edge(i).e
    }
    z    := s.z.start
    zRow := s.z.start
    for (k <- 0 until 3) {
      rgb(k)    := s.color(k).start
      rgbRow(k) := s.color(k).start
    }
    // An empty box has nothing to scan
    busy := s.xmin <= s.xmax && s.ymin <= s.ymax
  }.elsewhen(done) {
    when(x === tri.xmax && y === tri.ymax) {
      // The last pixel of the box: the scan is over
      busy := false.B
    }.elsewhen(x === tri.xmax) {
      // The end of a row: go to the first pixel of the next row
      x := tri.xmin
      y := y + 1.U
      for (i <- 0 until 3) {
        e(i)    := eRow(i) + tri.edge(i).stepY
        eRow(i) := eRow(i) + tri.edge(i).stepY
      }
      z    := zRow + tri.z.stepY
      zRow := zRow + tri.z.stepY
      for (k <- 0 until 3) {
        rgb(k)    := rgbRow(k) + tri.color(k).stepY
        rgbRow(k) := rgbRow(k) + tri.color(k).stepY
      }
    }.otherwise {
      // Go one pixel to the right
      x := x + 1.U
      for (i <- 0 until 3) {
        e(i) := e(i) + tri.edge(i).stepX
      }
      z := z + tri.z.stepX
      for (k <- 0 until 3) {
        rgb(k) := rgb(k) + tri.color(k).stepX
      }
    }
  }
}

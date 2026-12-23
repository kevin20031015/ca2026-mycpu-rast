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
}

/** One edge function: its value at the first pixel, and how much it changes per pixel to the right
  * (`stepX`) and per row down (`stepY`).
  */
class RasterEdge extends Bundle {
  val e     = SInt(Rasterizer.EdgeBits.W)
  val stepX = SInt(Rasterizer.EdgeBits.W)
  val stepY = SInt(Rasterizer.EdgeBits.W)
}

/** A triangle after setup: the box of pixels to scan (both ends included) and the three edges. */
class RasterSetup extends Bundle {
  val xmin = UInt(Rasterizer.CoordBits.W)
  val ymin = UInt(Rasterizer.CoordBits.W)
  val xmax = UInt(Rasterizer.CoordBits.W)
  val ymax = UInt(Rasterizer.CoordBits.W)
  val edge = Vec(3, new RasterEdge)
}

/** A pixel inside the triangle. */
class RasterFragment extends Bundle {
  val x = UInt(Rasterizer.CoordBits.W)
  val y = UInt(Rasterizer.CoordBits.W)
}

/** Milestone 1: the walker. It scans the box of one triangle, one pixel per cycle.
  *
  * It goes row by row from the top left. A pixel is inside the triangle when all three edge values
  * are 0 or more (setup has already added the top-left bias). Only pixels inside go out on `frag`.
  *
  * Moving one pixel right adds `stepX` to every edge value. Moving to the next row starts again from
  * the first pixel of the row above and adds `stepY`. If `frag` is not taken, everything holds.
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

  // The three edge values at this pixel
  val e = Reg(Vec(3, SInt(Rasterizer.EdgeBits.W)))

  // The same values at the first pixel of this row, to start the next row from
  val eRow = Reg(Vec(3, SInt(Rasterizer.EdgeBits.W)))

  val inside = e(0) >= 0.S && e(1) >= 0.S && e(2) >= 0.S

  io.setup.ready := !busy
  io.frag.valid  := busy && inside
  io.frag.bits.x := x
  io.frag.bits.y := y
  io.busy        := busy

  // This pixel is done when it is outside, or when it is inside and taken
  val done = busy && (!inside || io.frag.ready)

  // `+` keeps 32 bits, and the edges always fit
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
    }.otherwise {
      // Go one pixel to the right
      x := x + 1.U
      for (i <- 0 until 3) {
        e(i) := e(i) + tri.edge(i).stepX
      }
    }
  }
}

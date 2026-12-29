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

  /** Bits of a pixel address in a buffer, y * 320 + x. */
  val AddrBits = log2Ceil(Pixels)

  /** Bits of an edge value and its steps (signed). */
  val EdgeBits = 32

  /** A triangle has three edges: 0->1, 1->2, 2->0. */
  val Edges = 3

  /** Bits of a plane value and its steps (signed). Depth has 12 fraction bits, R, G and B 16. */
  val PlaneBits     = 32
  val DepthFracBits = 12
  val ColorFracBits = 16

  /** A stored depth: 16 bits, 0 is the nearest, 65535 the farthest. */
  val DepthBits = 16
  val DepthMax  = 65535

  /** R, G and B. A channel is 0 to 255. */
  val ColorPlanes = 3
  val ChannelMax  = 255

  /** A stored color: RGB565 (red in bits 15 to 11, green 10 to 5, blue 4 to 0). */
  val ColorBits = 16

  /** Blend mode 0, opaque: the only mode that writes depth, and the only one that tests with `<`. */
  val Opaque = 0

  /** The texture: 128 x 128 texels. A texel coordinate is 0 to 127 (7 bits). */
  val TexSize      = 128
  val TexBits      = 7
  val Level0Texels = TexSize * TexSize // 16,384 texels

  /** Fraction bits of a texel coordinate u or v. */
  val UvFracBits = 9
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

/** The commands of [[RasterCore]]. They run one at a time, in order. */
object RasterOp extends ChiselEnum {
  val Draw, Clear, Swap = Value
}

/** A triangle to draw, and how to test and write its depth. */
class RasterDraw extends Bundle {

  /** Blend mode, 0 to 3. */
  val mode = UInt(2.W)

  /** Depth test on. When off, every pixel passes. */
  val zTest = Bool()

  /** Depth writes on (from glDepthMask). Only mode 0 writes depth, with the test on or off. */
  val zWrite = Bool()

  val setup = new RasterSetup
}

/** What a clear fills: the back color buffer, the depth buffer, or both. */
class RasterClear extends Bundle {
  val color      = Bool()
  val depth      = Bool()
  val colorValue = UInt(Rasterizer.ColorBits.W)
  val depthValue = UInt(Rasterizer.DepthBits.W)
}

class RasterCommand extends Bundle {
  val op    = RasterOp()
  val draw  = new RasterDraw
  val clear = new RasterClear
}

/** A read port: `data` is the word at the `addr` of the cycle before. */
class RasterReadPort extends Bundle {
  val addr = Input(UInt(Rasterizer.AddrBits.W))
  val data = Output(UInt(16.W))
}

/** Milestones 2 and 3: the buffers, the depth test, clear and swap.
  *
  * Three on-chip buffers of 320 x 240 words of 16 bits: color buffers 0 and 1 (one is shown, the
  * front; the other is drawn into, the back) and one depth buffer.
  *
  * Commands:
  *   - Draw: the walker scans the triangle. Each pixel takes two steps: in step 1 its stored depth
  *     is read; in step 2 (the next cycle) the depth test runs and the pixel is written. A Draw
  *     takes one cycle per pixel of the box, plus one.
  *   - Clear: fills the back buffer and/or the depth buffer, one pixel per cycle (76,800 pixels).
  *   - Swap: waits for the next vertical blank, then swaps front and back and counts one frame.
  *
  * The next command is taken in the same cycle that step 2 writes the last pixel of a Draw. It
  * acts one cycle later at the earliest, so it sees that write, and the write still uses the mode
  * and depth settings of its own triangle.
  *
  * `scan` reads the front buffer for the display; `depth` reads the depth buffer for the tests.
  */
class RasterCore extends Module {
  import Rasterizer._

  val io = IO(new Bundle {
    val cmd         = Flipped(Decoupled(new RasterCommand))
    val vblank      = Input(Bool())
    val scan        = new RasterReadPort
    val depth       = new RasterReadPort
    val busy        = Output(Bool())
    val swapPending = Output(Bool())
    val frameCount  = Output(UInt(32.W))
  })

  val walker = Module(new RasterWalker)

  val depthMem  = SyncReadMem(Pixels, UInt(DepthBits.W))
  val colorMem0 = SyncReadMem(Pixels, UInt(ColorBits.W))
  val colorMem1 = SyncReadMem(Pixels, UInt(ColorBits.W))

  val front       = RegInit(0.U(1.W)) // which color buffer is shown: 0 or 1
  val frameCount  = RegInit(0.U(32.W))
  val swapPending = RegInit(false.B)

  // The settings of the triangle being drawn
  val mode   = Reg(UInt(2.W))
  val zTest  = Reg(Bool())
  val zWrite = Reg(Bool())

  // The clear in progress
  val clearing = RegInit(false.B)
  val clearAt  = Reg(UInt(AddrBits.W)) // the pixel it writes this cycle
  val clear    = Reg(new RasterClear)

  // ---- Commands ----

  // A new command is taken when the walker, the clear and the swap are all done
  val canTake = !walker.io.busy && !clearing && !swapPending
  val cmd     = io.cmd.bits
  io.cmd.ready := canTake

  // A Draw goes straight to the walker
  walker.io.setup.valid := io.cmd.valid && canTake && cmd.op === RasterOp.Draw
  walker.io.setup.bits  := cmd.draw.setup

  when(io.cmd.fire) {
    when(cmd.op === RasterOp.Draw) {
      mode   := cmd.draw.mode
      zTest  := cmd.draw.zTest
      zWrite := cmd.draw.zWrite
    }.elsewhen(cmd.op === RasterOp.Clear) {
      clear    := cmd.clear
      clearing := cmd.clear.color || cmd.clear.depth // a clear of nothing ends at once
      clearAt  := 0.U
    }.elsewhen(cmd.op === RasterOp.Swap) {
      swapPending := true.B
    }
  }

  // A pending swap happens at the vertical blank
  when(io.vblank && swapPending) {
    front       := ~front
    frameCount  := frameCount + 1.U
    swapPending := false.B
  }

  // ---- Step 1: a pixel arrives from the walker; read its stored depth ----

  val frag = walker.io.frag
  frag.ready := true.B // the walker never waits

  /** A depth plane value to a stored depth: drop the 12 fraction bits (rounds down), then clamp to
    * 0 to 65535.
    */
  def toDepth(z: SInt): UInt = {
    val whole = z >> DepthFracBits
    Mux(whole < 0.S, 0.U, Mux(whole > DepthMax.S, DepthMax.U, whole(15, 0)))
  }

  /** A color plane value to a channel: drop the 16 fraction bits (rounds down), then clamp to 0 to
    * 255.
    */
  def toChannel(v: SInt): UInt = {
    val whole = v >> ColorFracBits
    Mux(whole < 0.S, 0.U, Mux(whole > ChannelMax.S, ChannelMax.U, whole(7, 0)))
  }

  val fragAddr  = (frag.bits.y * Width.U + frag.bits.x)(AddrBits - 1, 0) // y * 320 + x
  val fragDepth = toDepth(frag.bits.z)
  val red       = toChannel(frag.bits.color(0))
  val green     = toChannel(frag.bits.color(1))
  val blue      = toChannel(frag.bits.color(2))
  // RGB565: the top 5 bits of red, 6 of green, 5 of blue
  val fragColor = Cat(red(7, 3), green(7, 2), blue(7, 3))

  val storedDepth = depthMem.read(fragAddr, frag.valid) // arrives in the next cycle

  // Keep the pixel for step 2
  val testValid = RegInit(false.B)
  val testAddr  = Reg(UInt(AddrBits.W))
  val testDepth = Reg(UInt(DepthBits.W))
  val testColor = Reg(UInt(ColorBits.W))

  testValid := frag.valid
  when(frag.valid) {
    testAddr  := fragAddr
    testDepth := fragDepth
    testColor := fragColor
  }

  // ---- Step 2: the depth test, and the writes ----

  // Mode 0 passes only when nearer (<); modes 1 to 3 also pass on a tie (<=)
  val opaque  = mode === Opaque.U
  val depthOk = Mux(opaque, testDepth < storedDepth, testDepth <= storedDepth)
  val pass    = testValid && (!zTest || depthOk)

  // Each buffer has one write port, used by the clear or by the drawing (never both at once)
  val writeAddr  = Mux(clearing, clearAt, testAddr)
  val writeDepth = Mux(clearing, clear.depthValue, testDepth)
  val writeColor = Mux(clearing, clear.colorValue, testColor)
  val depthWrite = Mux(clearing, clear.depth, pass && zWrite && opaque)
  val colorWrite = Mux(clearing, clear.color, pass)

  when(depthWrite) {
    depthMem.write(writeAddr, writeDepth)
  }
  // Colors go into the back buffer, the one that is not shown
  when(colorWrite && front === 1.U) {
    colorMem0.write(writeAddr, writeColor)
  }
  when(colorWrite && front === 0.U) {
    colorMem1.write(writeAddr, writeColor)
  }

  when(clearing) {
    clearAt := clearAt + 1.U
    when(clearAt === (Pixels - 1).U) {
      clearing := false.B
    }
  }

  // ---- Reads for the display and the tests ----

  val scan0 = colorMem0.read(io.scan.addr)
  val scan1 = colorMem1.read(io.scan.addr)
  // The words arrive one cycle after the address, so choose by `front` of that cycle
  io.scan.data := Mux(RegNext(front) === 0.U, scan0, scan1)

  io.depth.data := depthMem.read(io.depth.addr)

  io.busy        := walker.io.busy || testValid || clearing
  io.swapPending := swapPending
  io.frameCount  := frameCount
}

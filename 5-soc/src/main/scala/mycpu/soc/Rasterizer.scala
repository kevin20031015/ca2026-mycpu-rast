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

  /** A texel: R, G, B of 8 bits each (red in bits 23 to 16, green 15 to 8, blue 7 to 0). */
  val TexelBits = 24

  /** A texel index is row * 128 + column. It has 15 bits, but only 0 to 16,383 are stored; a write to
    * a larger one is ignored.
    */
  val TexIndexBits = 15

  /** Fraction bits of a texel coordinate u or v. */
  val UvFracBits = 9

  /** Bits of `uvShift`: u = S / Q * 2^uvShift, so uvShift is 0 to 31. */
  val UvShiftBits = 5

  /** Cycles from a pixel leaving the walker to its write into the buffers. */
  val WriteDelay = 5
}

/** One edge function: its value at the first pixel, and how much it changes per pixel to the right
  * (`stepX`) and per row down (`stepY`).
  */
class RasterEdge extends Bundle {
  val e     = SInt(Rasterizer.EdgeBits.W)
  val stepX = SInt(Rasterizer.EdgeBits.W)
  val stepY = SInt(Rasterizer.EdgeBits.W)
}

/** One value that changes across the triangle (depth, R, G, B, S, T or Q): its value at the first
  * pixel, and how much it changes per pixel to the right and per row down.
  */
class RasterPlane extends Bundle {
  val start = SInt(Rasterizer.PlaneBits.W)
  val stepX = SInt(Rasterizer.PlaneBits.W)
  val stepY = SInt(Rasterizer.PlaneBits.W)
}

/** A triangle after setup: the box of pixels to scan (both ends included), the three edges, the
  * depth plane, the R, G and B planes, and the texture planes S (s/w), T (t/w) and Q (1/w).
  */
class RasterSetup extends Bundle {
  val xmin  = UInt(Rasterizer.CoordBits.W)
  val ymin  = UInt(Rasterizer.CoordBits.W)
  val xmax  = UInt(Rasterizer.CoordBits.W)
  val ymax  = UInt(Rasterizer.CoordBits.W)
  val edge  = Vec(3, new RasterEdge)
  val z     = new RasterPlane
  val color = Vec(3, new RasterPlane) // R, G, B
  val s     = new RasterPlane
  val t     = new RasterPlane
  val q     = new RasterPlane
}

/** A pixel inside the triangle, with its depth, its R, G and B values, and its S, T and Q values. */
class RasterFragment extends Bundle {
  val x     = UInt(Rasterizer.CoordBits.W)
  val y     = UInt(Rasterizer.CoordBits.W)
  val z     = SInt(Rasterizer.PlaneBits.W)
  val color = Vec(3, SInt(Rasterizer.PlaneBits.W)) // R, G, B
  val s     = SInt(Rasterizer.PlaneBits.W)
  val t     = SInt(Rasterizer.PlaneBits.W)
  val q     = SInt(Rasterizer.PlaneBits.W)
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

  // The values at this pixel: three edges, the depth, R, G, B, and S, T, Q
  val e   = Reg(Vec(3, SInt(Rasterizer.EdgeBits.W)))
  val z   = Reg(SInt(Rasterizer.PlaneBits.W))
  val rgb = Reg(Vec(3, SInt(Rasterizer.PlaneBits.W)))
  val s   = Reg(SInt(Rasterizer.PlaneBits.W))
  val t   = Reg(SInt(Rasterizer.PlaneBits.W))
  val q   = Reg(SInt(Rasterizer.PlaneBits.W))

  // The same values at the first pixel of this row, to start the next row from
  val eRow   = Reg(Vec(3, SInt(Rasterizer.EdgeBits.W)))
  val zRow   = Reg(SInt(Rasterizer.PlaneBits.W))
  val rgbRow = Reg(Vec(3, SInt(Rasterizer.PlaneBits.W)))
  val sRow   = Reg(SInt(Rasterizer.PlaneBits.W))
  val tRow   = Reg(SInt(Rasterizer.PlaneBits.W))
  val qRow   = Reg(SInt(Rasterizer.PlaneBits.W))

  val inside = e(0) >= 0.S && e(1) >= 0.S && e(2) >= 0.S

  io.setup.ready     := !busy
  io.frag.valid      := busy && inside
  io.frag.bits.x     := x
  io.frag.bits.y     := y
  io.frag.bits.z     := z
  io.frag.bits.color := rgb
  io.frag.bits.s     := s
  io.frag.bits.t     := t
  io.frag.bits.q     := q
  io.busy            := busy

  // This pixel is done when it is outside, or when it is inside and taken
  val done = busy && (!inside || io.frag.ready)

  // `+` keeps 32 bits. The edges always fit. A plane value may wrap around outside the triangle, but
  // inside it is right again.
  when(io.setup.fire) {
    // A new triangle: start at its top left pixel
    val n = io.setup.bits
    tri := n
    x   := n.xmin
    y   := n.ymin
    for (i <- 0 until 3) {
      e(i)    := n.edge(i).e
      eRow(i) := n.edge(i).e
    }
    z    := n.z.start
    zRow := n.z.start
    for (k <- 0 until 3) {
      rgb(k)    := n.color(k).start
      rgbRow(k) := n.color(k).start
    }
    s    := n.s.start
    sRow := n.s.start
    t    := n.t.start
    tRow := n.t.start
    q    := n.q.start
    qRow := n.q.start
    // An empty box has nothing to scan
    busy := n.xmin <= n.xmax && n.ymin <= n.ymax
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
      s    := sRow + tri.s.stepY
      sRow := sRow + tri.s.stepY
      t    := tRow + tri.t.stepY
      tRow := tRow + tri.t.stepY
      q    := qRow + tri.q.stepY
      qRow := qRow + tri.q.stepY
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
      s := s + tri.s.stepX
      t := t + tri.t.stepX
      q := q + tri.q.stepX
    }
  }
}

/** The commands of [[RasterCore]]. They run in order. */
object RasterOp extends ChiselEnum {
  val Draw, Clear, Swap, Texel = Value
}

/** A triangle to draw, and how to test and write its depth and use the texture. */
class RasterDraw extends Bundle {

  /** Blend mode, 0 to 3. */
  val mode = UInt(2.W)

  /** Depth test on. When off, every pixel passes. */
  val zTest = Bool()

  /** Depth writes on (from glDepthMask). Only mode 0 writes depth, with the test on or off. */
  val zWrite = Bool()

  /** Texturing on: the color is the texel times the Gouraud color. */
  val texture = Bool()

  /** The texel coordinates are u = S / Q * 2^uvShift and v = T / Q * 2^uvShift, in texels. */
  val uvShift = UInt(Rasterizer.UvShiftBits.W)

  val setup = new RasterSetup
}

/** What a clear fills: the back color buffer, the depth buffer, or both. */
class RasterClear extends Bundle {
  val color      = Bool()
  val depth      = Bool()
  val colorValue = UInt(Rasterizer.ColorBits.W)
  val depthValue = UInt(Rasterizer.DepthBits.W)
}

/** One texel to write into the texture. */
class RasterTexel extends Bundle {
  val index = UInt(Rasterizer.TexIndexBits.W) // row * 128 + column
  val rgb   = UInt(Rasterizer.TexelBits.W)
}

class RasterCommand extends Bundle {
  val op    = RasterOp()
  val draw  = new RasterDraw
  val clear = new RasterClear
  val texel = new RasterTexel
}

/** A read port: `data` is the word at the `addr` of the cycle before. */
class RasterReadPort extends Bundle {
  val addr = Input(UInt(Rasterizer.AddrBits.W))
  val data = Output(UInt(16.W))
}

/** A pixel on its way from the walker to the buffers, with the settings of its own triangle. */
class RasterPixel extends Bundle {
  val addr    = UInt(Rasterizer.AddrBits.W)
  val depth   = UInt(Rasterizer.DepthBits.W)
  val red     = UInt(8.W)
  val green   = UInt(8.W)
  val blue    = UInt(8.W)
  val s       = SInt(Rasterizer.PlaneBits.W)
  val t       = SInt(Rasterizer.PlaneBits.W)
  val mode    = UInt(2.W)
  val zTest   = Bool()
  val zWrite  = Bool()
  val texture = Bool()
  val uvShift = UInt(Rasterizer.UvShiftBits.W)
}

/** Milestones 2 to 4: the buffers, the depth test, clear, swap, and the texture.
  *
  * Three on-chip buffers of 320 x 240 words of 16 bits: color buffers 0 and 1 (one is shown, the
  * front; the other is drawn into, the back) and one depth buffer. One texture of 128 x 128 texels.
  *
  * Commands:
  *   - Draw: the walker scans the triangle, one pixel of the box per cycle. Each pixel takes six
  *     steps, one per cycle (see below), and is written in step 6. A Draw takes one cycle per
  *     pixel of the box, plus one; the next Draw can start while its pixels are still on their way.
  *   - Clear: fills the back buffer and/or the depth buffer, one pixel per cycle (76,800 pixels).
  *   - Swap: waits for the next vertical blank, then swaps front and back and counts one frame.
  *   - Texel: writes one texel of the texture, in one cycle.
  *
  * A Clear, a Swap or a Texel waits until every pixel before it is written. Each pixel carries the
  * mode, depth and texture settings of its own triangle.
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
  val recip  = Module(new Recip)

  val depthMem  = SyncReadMem(Pixels, UInt(DepthBits.W))
  val colorMem0 = SyncReadMem(Pixels, UInt(ColorBits.W))
  val colorMem1 = SyncReadMem(Pixels, UInt(ColorBits.W))
  val texMem    = SyncReadMem(Level0Texels, UInt(TexelBits.W)) // row * 128 + column

  val front       = RegInit(0.U(1.W)) // which color buffer is shown: 0 or 1
  val frameCount  = RegInit(0.U(32.W))
  val swapPending = RegInit(false.B)

  // The settings of the triangle being scanned; each pixel takes a copy in step 1
  val mode    = Reg(UInt(2.W))
  val zTest   = Reg(Bool())
  val zWrite  = Reg(Bool())
  val texture = Reg(Bool())
  val uvShift = Reg(UInt(UvShiftBits.W))

  // The clear in progress
  val clearing = RegInit(false.B)
  val clearAt  = Reg(UInt(AddrBits.W)) // the pixel it writes this cycle
  val clear    = Reg(new RasterClear)

  // The pixels on their way to the buffers: validN says whether step N holds one, pixelN is it
  val valid2 = RegInit(false.B)
  val valid3 = RegInit(false.B)
  val valid4 = RegInit(false.B)
  val valid5 = RegInit(false.B)
  val valid6 = RegInit(false.B)
  val pixel2 = Reg(new RasterPixel)
  val pixel3 = Reg(new RasterPixel)
  val pixel4 = Reg(new RasterPixel)
  val pixel5 = Reg(new RasterPixel)
  val pixel6 = Reg(new RasterPixel)

  // ---- Commands ----

  // The walker is free, no clear runs and no swap waits
  val idle = !walker.io.busy && !clearing && !swapPending
  // Every pixel is written
  val drained = !valid2 && !valid3 && !valid4 && !valid5 && !valid6

  // A Draw can start while the pixels before it are on their way; the other commands wait for them
  val cmd     = io.cmd.bits
  val canTake = Mux(cmd.op === RasterOp.Draw, idle, idle && drained)
  io.cmd.ready := canTake

  // A Draw goes straight to the walker
  walker.io.setup.valid := io.cmd.valid && canTake && cmd.op === RasterOp.Draw
  walker.io.setup.bits  := cmd.draw.setup

  when(io.cmd.fire) {
    when(cmd.op === RasterOp.Draw) {
      mode    := cmd.draw.mode
      zTest   := cmd.draw.zTest
      zWrite  := cmd.draw.zWrite
      texture := cmd.draw.texture
      uvShift := cmd.draw.uvShift
    }.elsewhen(cmd.op === RasterOp.Clear) {
      clear    := cmd.clear
      clearing := cmd.clear.color || cmd.clear.depth // a clear of nothing ends at once
      clearAt  := 0.U
    }.elsewhen(cmd.op === RasterOp.Swap) {
      swapPending := true.B
    }.elsewhen(cmd.op === RasterOp.Texel) {
      // Only the indices 0 to 16,383 are stored
      when(cmd.texel.index < Level0Texels.U) {
        texMem.write(cmd.texel.index(13, 0), cmd.texel.rgb)
      }
    }
  }

  // A pending swap happens at the vertical blank
  when(io.vblank && swapPending) {
    front       := ~front
    frameCount  := frameCount + 1.U
    swapPending := false.B
  }

  // ---- Step 1: a pixel leaves the walker; start the reciprocal of its Q (1/w) ----

  val frag = walker.io.frag
  frag.ready := true.B // nothing makes the walker wait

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

  val pixel1 = Wire(new RasterPixel)
  pixel1.addr    := (frag.bits.y * Width.U + frag.bits.x)(AddrBits - 1, 0) // y * 320 + x
  pixel1.depth   := toDepth(frag.bits.z)
  pixel1.red     := toChannel(frag.bits.color(0))
  pixel1.green   := toChannel(frag.bits.color(1))
  pixel1.blue    := toChannel(frag.bits.color(2))
  pixel1.s       := frag.bits.s
  pixel1.t       := frag.bits.t
  pixel1.mode    := mode
  pixel1.zTest   := zTest
  pixel1.zWrite  := zWrite
  pixel1.texture := texture
  pixel1.uvShift := uvShift

  // Q is at least 1 in a real triangle; 0 and below count as 1
  recip.io.inValid := frag.valid
  recip.io.d       := Mux(frag.bits.q > 0.S, frag.bits.q.asUInt, 1.U)

  // ---- Steps 2 to 4: the pixel waits for the reciprocal ----

  valid2 := frag.valid
  pixel2 := pixel1
  valid3 := valid2
  pixel3 := pixel2
  valid4 := valid3
  pixel4 := pixel3
  valid5 := valid4
  pixel5 := pixel4

  // ---- Step 5: the texel coordinates; read the texel and the stored depth ----

  // The reciprocal of this pixel's Q is here: 1/Q is about y / 2^(17 + e). In texels with 9
  // fraction bits, u = S / Q * 2^uvShift * 2^9 = S * y * 2^uvShift / 2^(8 + e). It is computed as
  // (S * y * 2^23) / 2^(31 + e - uvShift), so that the right shift is never negative (uvShift is at
  // most 31). The right shift of a signed number rounds down
  // `Recip` rounds y down, so that 1/1 comes out as 131,071 / 131,072. With 1 more it is exactly 1,
  // and a picture drawn without perspective (Q the same power of 2 everywhere) gets exact coordinates
  val y    = (recip.io.y +& 1.U).zext // positive
  val down = 31.U +& recip.io.e - pixel5.uvShift
  val uAll = ((pixel5.s * y) << 23) >> down
  val vAll = ((pixel5.t * y) << 23) >> down

  // Keep 7 integer bits and 9 fraction bits: dropping the higher bits wraps the coordinate to 0 to
  // 127 (GL_REPEAT). The pixel takes the texel that the coordinate falls in (nearest)
  val u        = uAll(15, 0)
  val v        = vAll(15, 0)
  val texIndex = Cat(v(15, 9), u(15, 9)) // row * 128 + column

  val texel6  = texMem.read(texIndex, valid5) // arrives in the next cycle
  val stored6 = depthMem.read(pixel5.addr, valid5)

  valid6 := valid5
  pixel6 := pixel5

  // ---- Step 6: the color, the depth test, and the writes ----

  // Texturing multiplies each channel of the texel by the Gouraud channel: texel * color / 255,
  // rounded down (255 keeps the texel as it is)
  val red   = Mux(pixel6.texture, (texel6(23, 16) * pixel6.red) / 255.U, pixel6.red)
  val green = Mux(pixel6.texture, (texel6(15, 8) * pixel6.green) / 255.U, pixel6.green)
  val blue  = Mux(pixel6.texture, (texel6(7, 0) * pixel6.blue) / 255.U, pixel6.blue)
  // RGB565: the top 5 bits of red, 6 of green, 5 of blue
  val color = Cat(red(7, 3), green(7, 2), blue(7, 3))

  // Mode 0 passes only when nearer (<); modes 1 to 3 also pass on a tie (<=)
  val opaque  = pixel6.mode === Opaque.U
  val depthOk = Mux(opaque, pixel6.depth < stored6, pixel6.depth <= stored6)
  val pass    = valid6 && (!pixel6.zTest || depthOk)

  // Each buffer has one write port, used by the clear or by the drawing (never both at once)
  val writeAddr  = Mux(clearing, clearAt, pixel6.addr)
  val writeDepth = Mux(clearing, clear.depthValue, pixel6.depth)
  val writeColor = Mux(clearing, clear.colorValue, color)
  val depthWrite = Mux(clearing, clear.depth, pass && pixel6.zWrite && opaque)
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

  io.busy        := walker.io.busy || !drained || clearing
  io.swapPending := swapPending
  io.frameCount  := frameCount
}

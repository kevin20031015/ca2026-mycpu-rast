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

  /** The blend modes: how a new color is combined with the stored one. Mode 0 is the only one that
    * writes depth, and the only one that tests with `<`.
    */
  val Opaque   = 0 // new
  val Alpha    = 1 // new * alpha / 255 + old * (255 - alpha) / 255
  val Add      = 2 // new + old, at most 255
  val Multiply = 3 // new * old / 255

  /** The texture: 128 x 128 texels. A texel coordinate is 0 to 127 (7 bits). */
  val TexSize = 128
  val TexBits = 7

  /** A texel: R, G, B of 8 bits each (red in bits 23 to 16, green 15 to 8, blue 7 to 0). */
  val TexelBits = 24

  /** The texture comes in eight sizes, each half of the one before: level 0 is 128 x 128, level 7 is
    * 1 x 1. Far away, a pixel covers many texels, so a smaller level is used (mipmapping).
    */
  val Levels    = 8
  val LevelBits = 3

  /** The index of the first texel of each level: level 0 comes first, and each level is row by row. */
  val LevelStart   = Seq(0, 16384, 20480, 21504, 21760, 21824, 21840, 21844)
  val AllTexels    = 21845
  val TexIndexBits = 15

  /** The texels lie in four memories, the banks: even or odd column, times even or odd row. So the
    * four texels of any 2 x 2 square can be read in one cycle. This is where each level starts in a
    * bank; the one texel of level 7 is in bank 0.
    */
  val Banks        = 4
  val BankStart    = Seq(0, 4096, 5120, 5376, 5440, 5456, 5460, 5461)
  val BankTexels   = 5462
  val BankAddrBits = 13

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

/** A triangle to draw, and how to test and write its depth, use the texture and blend its color. */
class RasterDraw extends Bundle {

  /** Blend mode, 0 to 3 ([[Rasterizer.Opaque]] and the three after it). */
  val mode = UInt(2.W)

  /** How much of the new color mode 1 takes: 0 is none, 255 is all. One value for the triangle. */
  val alpha = UInt(8.W)

  /** Depth test on. When off, every pixel passes. */
  val zTest = Bool()

  /** Depth writes on (from glDepthMask). Only mode 0 writes depth, with the test on or off. */
  val zWrite = Bool()

  /** Texturing on: the color is the texel times the Gouraud color. */
  val texture = Bool()

  /** Mipmaps and bilinear filtering on. When off, the nearest texel of level 0 is used. */
  val filter = Bool()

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
  val index = UInt(Rasterizer.TexIndexBits.W) // 0 to 21,844; level 0 is row * 128 + column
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
  val level   = UInt(Rasterizer.LevelBits.W) // of the texture; 0 when the filter is off
  val mode    = UInt(2.W)
  val alpha   = UInt(8.W)
  val zTest   = Bool()
  val zWrite  = Bool()
  val texture = Bool()
  val filter  = Bool()
  val uvShift = UInt(Rasterizer.UvShiftBits.W)
}

/** Milestones 2 to 5: the buffers, the depth test, clear, swap, the texture, and blending.
  *
  * Three on-chip buffers of 320 x 240 words of 16 bits: color buffers 0 and 1 (one is shown, the
  * front; the other is drawn into, the back) and one depth buffer. One texture of 128 x 128 texels,
  * with its seven smaller levels.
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
  // The texture; bank b has the texels whose column is odd when bit 0 of b is 1, and whose row is odd
  // when bit 1 of b is 1
  val texMem = Seq.fill(Banks)(SyncReadMem(BankTexels, UInt(TexelBits.W)))

  val front       = RegInit(0.U(1.W)) // which color buffer is shown: 0 or 1
  val frameCount  = RegInit(0.U(32.W))
  val swapPending = RegInit(false.B)

  // The settings of the triangle being scanned; each pixel takes a copy in step 1
  val mode    = Reg(UInt(2.W))
  val alpha   = Reg(UInt(8.W))
  val zTest   = Reg(Bool())
  val zWrite  = Reg(Bool())
  val texture = Reg(Bool())
  val filter  = Reg(Bool())
  val uvShift = Reg(UInt(UvShiftBits.W))
  // Its texture planes, for their steps
  val planeS = Reg(new RasterPlane)
  val planeT = Reg(new RasterPlane)
  val planeQ = Reg(new RasterPlane)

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

  /** The address in its bank of the texel at column `col` and row `row` of a level. */
  def bankAddress(level: UInt, col: UInt, row: UInt): UInt = {
    val start = VecInit(BankStart.map(_.U(BankAddrBits.W)))(level)
    // A bank has 2^(6 - level) texels of each row. In level 7 the shift is wrong, but row / 2 is 0
    val rows = row(TexBits - 1, 1) << (6.U - level)
    (start + rows + col(TexBits - 1, 1))(BankAddrBits - 1, 0)
  }

  // ---- Commands ----

  // The walker is free, no clear runs and no swap waits
  val idle = !walker.io.busy && !clearing && !swapPending
  // Every pixel is written
  val drained = !valid2 && !valid3 && !valid4 && !valid5 && !valid6

  // A Draw can start while the pixels before it are on their way; the other commands wait for them
  val cmd     = io.cmd.bits
  val canTake = Mux(cmd.op === RasterOp.Draw, idle, idle && drained)
  io.cmd.ready := canTake

  // The level of a new texel: how many levels after level 0 start at or before its index
  val texelLevel  = PopCount((1 until Levels).map(l => cmd.texel.index >= LevelStart(l).U))
  val texelOffset = cmd.texel.index - VecInit(LevelStart.map(_.U(TexIndexBits.W)))(texelLevel) // in its level
  val texelRow = (texelOffset >> (7.U - texelLevel))(TexBits - 1, 0) // a row has 2^(7 - level) texels
  val texelCol = texelOffset(TexBits - 1, 0) & (127.U >> texelLevel)

  // A Draw goes straight to the walker
  walker.io.setup.valid := io.cmd.valid && canTake && cmd.op === RasterOp.Draw
  walker.io.setup.bits  := cmd.draw.setup

  when(io.cmd.fire) {
    when(cmd.op === RasterOp.Draw) {
      mode    := cmd.draw.mode
      alpha   := cmd.draw.alpha
      zTest   := cmd.draw.zTest
      zWrite  := cmd.draw.zWrite
      texture := cmd.draw.texture
      filter  := cmd.draw.filter
      uvShift := cmd.draw.uvShift
      planeS  := cmd.draw.setup.s
      planeT  := cmd.draw.setup.t
      planeQ  := cmd.draw.setup.q
    }.elsewhen(cmd.op === RasterOp.Clear) {
      clear    := cmd.clear
      clearing := cmd.clear.color || cmd.clear.depth // a clear of nothing ends at once
      clearAt  := 0.U
    }.elsewhen(cmd.op === RasterOp.Swap) {
      swapPending := true.B
    }.elsewhen(cmd.op === RasterOp.Texel) {
      // An index past the last texel writes nothing
      when(cmd.texel.index < AllTexels.U) {
        for (b <- 0 until Banks) {
          when(b.U === Cat(texelRow(0), texelCol(0))) {
            texMem(b).write(bankAddress(texelLevel, texelCol, texelRow), cmd.texel.rgb)
          }
        }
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

  // The level of the texture. One pixel to the right, u changes by about
  //   (S.stepX * Q - S * Q.stepX) / Q^2 * 2^uvShift
  // texels; v, and one row down, are alike. The largest of the four chooses the level: level l from
  // 2^l texels on. Both sides are multiplied by Q^2, so nothing is divided or rounded. The driver
  // must scale S, T and Q so that their steps fit in 32 bits
  def slope(value: SInt, step: SInt, qStep: SInt): UInt =
    (step * frag.bits.q -& value * qStep).abs.asUInt

  def larger(a: UInt, b: UInt): UInt = Mux(a > b, a, b)

  val slopeX    = larger(slope(frag.bits.s, planeS.stepX, planeQ.stepX), slope(frag.bits.t, planeT.stepX, planeQ.stepX))
  val slopeY    = larger(slope(frag.bits.s, planeS.stepY, planeQ.stepY), slope(frag.bits.t, planeT.stepY, planeQ.stepY))
  val slopeMost = larger(slopeX, slopeY) << uvShift
  val qSquare   = (frag.bits.q * frag.bits.q).asUInt
  val level     = PopCount((1 until Levels).map(l => slopeMost >= (qSquare << l)))

  val pixel1 = Wire(new RasterPixel)
  pixel1.addr    := (frag.bits.y * Width.U + frag.bits.x)(AddrBits - 1, 0) // y * 320 + x
  pixel1.depth   := toDepth(frag.bits.z)
  pixel1.red     := toChannel(frag.bits.color(0))
  pixel1.green   := toChannel(frag.bits.color(1))
  pixel1.blue    := toChannel(frag.bits.color(2))
  pixel1.s       := frag.bits.s
  pixel1.t       := frag.bits.t
  pixel1.level   := Mux(filter, level, 0.U)
  pixel1.mode    := mode
  pixel1.alpha   := alpha
  pixel1.zTest   := zTest
  pixel1.zWrite  := zWrite
  pixel1.texture := texture
  pixel1.filter  := filter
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

  // ---- Step 5: the texel coordinates; read the texels, the stored depth and the old color ----

  // The reciprocal of this pixel's Q is here: 1/Q is about y / 2^(17 + e). In texels with 9
  // fraction bits, u = S / Q * 2^uvShift * 2^9 = S * y * 2^uvShift / 2^(8 + e). It is computed as
  // (S * y * 2^23) / 2^(31 + e - uvShift), so that the right shift is never negative (uvShift is at
  // most 31). The right shift of a signed number rounds down.
  // `Recip` rounds y down, so that 1/1 comes out as 131,071 / 131,072. With 1 more it is exactly 1,
  // and a picture drawn without perspective (Q the same power of 2 everywhere) gets exact coordinates
  val y    = (recip.io.y +& 1.U).zext // positive
  val down = 31.U +& recip.io.e - pixel5.uvShift
  val uAll = ((pixel5.s * y) << 23) >> down
  val vAll = ((pixel5.t * y) << 23) >> down

  // Keep 7 integer bits and 9 fraction bits: dropping the higher bits wraps the coordinate to 0 to
  // 127 (GL_REPEAT)
  val u = uAll(15, 0)
  val v = vAll(15, 0)

  // The four texels to read. With the filter off, only `left`, `top` counts. With it on, a texel is a
  // point at its center, 0.5: the integer part of u - 0.5 is the texel to the left, and the fraction
  // says how far u is on its way to the texel to the right
  val half    = Mux(pixel5.filter, 256.U, 0.U)       // 0.5, with 9 fraction bits
  val uFrom   = ((u >> pixel5.level) - half)(15, 0)
  val vFrom   = ((v >> pixel5.level) - half)(15, 0)
  val last    = 127.U(TexBits.W) >> pixel5.level     // the last column and row of the level
  val left    = uFrom(15, 9) & last
  val right   = (uFrom(15, 9) + 1.U) & last          // after the last column comes column 0 again
  val top     = vFrom(15, 9) & last
  val bottom  = (vFrom(15, 9) + 1.U) & last
  val toRight = Mux(pixel5.filter, uFrom(8, 0), 0.U) // 0 to 511, out of 512
  val toBelow = Mux(pixel5.filter, vFrom(8, 0), 0.U)

  // Of two columns next to each other, one is even and one is odd, and the same for the rows, so each
  // bank has one of the four texels
  val texel6 = Wire(Vec(Banks, UInt(TexelBits.W))) // arrive in the next cycle
  for (b <- 0 until Banks) {
    val col = Mux(left(0) === (b & 1).U, left, right)
    val row = Mux(top(0) === (b >> 1).U, top, bottom)
    texel6(b) := texMem(b).read(bankAddress(pixel5.level, col, row), valid5)
  }

  // The depth and the color that are there now. They are read one cycle before this pixel writes, and
  // there is a free cycle between two triangles, so a triangle always sees what the one before wrote.
  // Do not read them earlier. One cycle earlier, a read can meet the write before it in the same cycle,
  // and what a memory gives then is not defined. The simulation gives the new value, so no test fails
  val stored6 = depthMem.read(pixel5.addr, valid5)
  val color6  = Mux(front === 1.U, colorMem0.read(pixel5.addr, valid5), colorMem1.read(pixel5.addr, valid5))

  valid6 := valid5
  pixel6 := pixel5
  // For step 6: which bank has which texel, and the fractions
  val leftOdd6   = RegNext(left(0))
  val rightOdd6  = RegNext(right(0))
  val topOdd6    = RegNext(top(0))
  val bottomOdd6 = RegNext(bottom(0))
  val toRight6   = RegNext(toRight)
  val toBelow6   = RegNext(toBelow)

  // ---- Step 6: the color, the depth test, and the writes ----

  val topLeft     = texel6(Cat(topOdd6, leftOdd6))
  val topRight    = texel6(Cat(topOdd6, rightOdd6))
  val bottomLeft  = texel6(Cat(bottomOdd6, leftOdd6))
  val bottomRight = texel6(Cat(bottomOdd6, rightOdd6))

  /** One channel (its top bit is `hi`) of the mix; the four weights add up to 512 * 512. */
  def mix(hi: Int): UInt = {
    val toLeft  = 512.U - toRight6
    val toAbove = 512.U - toBelow6
    val sum     =
      topLeft(hi, hi - 7) * toLeft * toAbove +
        topRight(hi, hi - 7) * toRight6 * toAbove +
        bottomLeft(hi, hi - 7) * toLeft * toBelow6 +
        bottomRight(hi, hi - 7) * toRight6 * toBelow6
    (sum >> 18)(7, 0)
  }

  /** a * b / 255, rounded down: `a` when b is 255, and 0 when b is 0. */
  def times(a: UInt, b: UInt): UInt = ((a * b) / 255.U)(7, 0)

  val red   = Mux(pixel6.texture, times(mix(23), pixel6.red), pixel6.red)
  val green = Mux(pixel6.texture, times(mix(15), pixel6.green), pixel6.green)
  val blue  = Mux(pixel6.texture, times(mix(7), pixel6.blue), pixel6.blue)

  // The old color, from 5, 6 and 5 bits back to 8: the low bits repeat the high ones, so that 0 stays
  // 0 and the largest value becomes 255
  val oldRed   = Cat(color6(15, 11), color6(15, 13))
  val oldGreen = Cat(color6(10, 5), color6(10, 9))
  val oldBlue  = Cat(color6(4, 0), color6(4, 2))

  /** One channel of the new color and the old one, by the blend mode. */
  def blend(now: UInt, old: UInt): UInt = {
    val sum = now +& old
    MuxLookup(pixel6.mode, now)(
      Seq(
        Alpha.U    -> (times(now, pixel6.alpha) + times(old, 255.U - pixel6.alpha)),
        Add.U      -> Mux(sum > ChannelMax.U, ChannelMax.U, sum(7, 0)),
        Multiply.U -> times(now, old)
      )
    )
  }

  // RGB565: the top 5 bits of red, 6 of green, 5 of blue
  val color = Cat(blend(red, oldRed)(7, 3), blend(green, oldGreen)(7, 2), blend(blue, oldBlue)(7, 3))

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

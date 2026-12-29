package mycpu.soc

import chisel3._
import chisel3.util._

/** Numbers of [[Recip]]. */
object Recip {

  /** Cycles from an input to its result. */
  val Latency = 4

  /** Bits of the result `y`. */
  val YBits = 17

  /** Entry `i` of the table of first guesses: 1/m * 2^17, rounded, for m at the middle of
    * 1 + i/256 to 1 + (i+1)/256. That is 2^17 / (1 + (i + 0.5)/256) = 2^26 / (513 + 2i).
    */
  def seed(i: Int): Int = {
    val b = 513 + 2 * i
    ((1 << 27) + b) / (2 * b) // 2^26 / b, to the nearest (it is never a tie: b is odd)
  }
}

/** Milestone 4: the reciprocal 1/d of a whole number d, one per cycle, 4 cycles later.
  *
  * Write d = m * 2^e, with m from 1 to just under 2 (e is the position of the top 1 bit of d). Then
  * 1/d = (1/m) * 2^-e. The unit gives `e`, and `y`, close to 1/m * 2^17 (65,535 to 131,071):
  *
  * 1/d is about y / 2^(17 + e)
  *
  * `y` starts from a table of 256 first guesses, good to about 9 bits, then takes one Newton step,
  * y = y0 * (2 - m * y0), which about doubles the good bits. d = 0 counts as 1.
  *
  *   - Step 1: e, and m with 23 fraction bits.
  *   - Step 2: the first guess y0 from the table, by the top 8 fraction bits of m.
  *   - Step 3: 2 - m * y0.
  *   - Step 4: y0 * (2 - m * y0).
  */
class Recip extends Module {
  val io = IO(new Bundle {
    val inValid  = Input(Bool())
    val d        = Input(UInt(32.W))
    val outValid = Output(Bool())
    val y        = Output(UInt(Recip.YBits.W))
    val e        = Output(UInt(5.W))
  })

  val table = Wire(Vec(256, UInt(Recip.YBits.W)))
  for (i <- 0 until 256) {
    table(i) := Recip.seed(i).U
  }

  // ---- Step 1: e is the position of the top 1 bit; shifting it to bit 31 gives m * 2^31 ----
  val d    = Mux(io.d === 0.U, 1.U(32.W), io.d)
  val top  = Log2(d)
  val norm = (d << (31.U - top))(31, 0)

  val valid1 = RegNext(io.inValid, false.B)
  val m1     = RegNext(norm(31, 8)) // m * 2^23 (24 bits)
  val e1     = RegNext(top)

  // ---- Step 2: the first guess ----
  val valid2 = RegNext(valid1, false.B)
  val m2     = RegNext(m1)
  val e2     = RegNext(e1)
  val y0At2  = RegNext(table(m1(22, 15))) // 1/m * 2^17, about

  // ---- Step 3: 2 - m * y0, with 40 fraction bits (m * y0 has 23 + 17) ----
  val twoMinus = (BigInt(1) << 41).U(42.W) - m2 * y0At2

  val valid3    = RegNext(valid2, false.B)
  val e3        = RegNext(e2)
  val y0At3     = RegNext(y0At2)
  val twoMinus3 = RegNext(twoMinus)

  // ---- Step 4: y = y0 * (2 - m * y0), back to 17 fraction bits ----
  val product = y0At3 * twoMinus3

  val valid4 = RegNext(valid3, false.B)
  val e4     = RegNext(e3)
  val y4     = RegNext((product >> 40)(Recip.YBits - 1, 0))

  io.outValid := valid4
  io.y        := y4
  io.e        := e4
}

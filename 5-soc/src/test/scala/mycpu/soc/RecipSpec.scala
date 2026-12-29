package mycpu.soc

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Milestone 4: [[Recip]] alone, against [[RasterModel.recip]], bit for bit: every input below
  * 2^16, every power of two and its two neighbors, and random inputs from seed 1.
  *
  * The number of random inputs is 1,000,000 by default; `-Dmycpu.t5.recip.random=N` changes it.
  */
class RecipSpec extends AnyFlatSpec with ChiselSim {

  private val randomCount = sys.props.getOrElse("mycpu.t5.recip.random", "1000000").toInt

  /** The inputs: every one below 2^16, every power of two and its two neighbors (within 32 bits),
    * then `randomCount` random ones from seed 1.
    */
  private def inputs(): ArrayBuffer[Long] = {
    val all = ArrayBuffer[Long]()
    for (d <- 0L until (1L << 16)) {
      all += d
    }
    for (k <- 0 until 32) {
      val p = 1L << k
      all += p - 1
      all += p
      all += p + 1
    }
    all += (1L << 32) - 1 // the neighbor below 2^32
    val rng = new scala.util.Random(1)
    for (i <- 0 until randomCount) {
      all += rng.nextInt().toLong & 0xffffffffL
    }
    all
  }

  behavior of "Recip"

  it should "match the model on every input below 2^16, the powers of two and their neighbors, and random inputs" in {
    val ds = inputs()
    simulate(new Recip) { c =>
      c.io.inValid.poke(false.B)
      c.reset.poke(true.B)
      c.clock.step()
      c.reset.poke(false.B)

      // One input per cycle; the result of input i comes out in the cycle of input i + 4
      var mismatches = 0
      var worst      = 0.0
      for (i <- 0 until ds.size + Recip.Latency) {
        if (i < ds.size) {
          c.io.inValid.poke(true.B)
          c.io.d.poke(ds(i).U(32.W))
        } else {
          c.io.inValid.poke(false.B)
        }
        val j = i - Recip.Latency
        if (j >= 0) {
          assert(c.io.outValid.peek().litToBoolean, s"input $j: no result 4 cycles later")
          val (wantY, wantE) = RasterModel.recip(ds(j))
          val gotY           = c.io.y.peek().litValue.toLong
          val gotE           = c.io.e.peek().litValue.toInt
          if (gotY != wantY || gotE != wantE) {
            if (mismatches < 10) {
              info(s"d = ${ds(j)}: got (y, e) = ($gotY, $gotE), want ($wantY, $wantE)")
            }
            mismatches += 1
          }
          // How close y / 2^(17 + e) is to 1/d (0 counts as 1)
          var d = ds(j).toDouble
          if (d == 0) d = 1
          val error = math.abs(wantY.toDouble / math.pow(2, 17 + wantE) * d - 1)
          worst = math.max(worst, error)
        } else {
          assert(!c.io.outValid.peek().litToBoolean, s"cycle $i: a result before any input")
        }
        c.clock.step()
      }
      c.io.inValid.poke(false.B)
      assert(!c.io.outValid.peek().litToBoolean, "a result after the last input")
      assert(mismatches == 0, s"$mismatches of ${ds.size} inputs differ from the model")
      assert(worst < 1.0 / 32768, s"the relative error reaches $worst")
      info(
        s"${ds.size} inputs (65,536 below 2^16, 97 powers of two and neighbors, $randomCount random), 0 mismatches; " +
          f"largest relative error $worst%.3g"
      )
    }
  }
}

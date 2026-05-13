package gr_accelerator.decoder

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers
import gr_accelerator.common.GRDecoderConfig

class DecodeUnitGRSpec extends AnyFreeSpec with Matchers with ChiselSim {
    "DecodeUnit_GR should correctly decode GR streams" in {
        implicit val p = GRDecoderConfig.default
        simulate(new DecodeUnitGR(p)) { dut =>
            dut.reset.poke(true.B)
            dut.clock.step()
            dut.reset.poke(false.B)
            dut.clock.step()

            def s(bitString: String): BigInt = {
                val padded = bitString.padTo(p.grChunkWidth, '0')
                BigInt(padded, 2)
            }

            def runTest(
                testName: String,
                k_in: Int,
                bits: String,
                exp_q: Int,
                exp_r: Int,
                exp_len: Int,
                exp_err: Boolean = false
            ): Unit = {
                println(
                  s"Test ($testName): k=${k_in + 1}, bits=$bits"
                )
                dut.io.k_in.poke(k_in.U)
                dut.io.aligned_chunk.poke(s(bits))
                dut.clock.step(1)
                dut.io.final_q.expect(exp_q.U)
                dut.io.final_r.expect(exp_r.U)
                dut.io.consumed_bits_gr.expect(exp_len.U)
                dut.io.error.expect(exp_err.B)
            }

            runTest(
              "1: Fast k=1",
              k_in = 0,
              bits = "1101",
              exp_q = 2,
              exp_r = 1,
              exp_len = 4
            )

            runTest(
              "2: Fast k=2",
              k_in = 1,
              bits = "1011",
              exp_q = 1,
              exp_r = 3,
              exp_len = 4
            )

            runTest(
              "3: Fast k=1",
              k_in = 0,
              bits = "1111100",
              exp_q = 5,
              exp_r = 0,
              exp_len = 7
            )

            runTest(
              "4: Fast k=2",
              k_in = 1,
              bits = "111001",
              exp_r = 1,
              exp_len = 6
            )

            runTest(
              "5: Fast Path Miss",
              k_in = 0,
              bits = "11101",
              exp_q = 3,
              exp_r = 1,
              exp_len = 5
            )

            val q15_k1_r0 =
                "1" * 15 + "0" + "0"
            runTest(
              "6: Slow qMax k=1",
              k_in = 0,
              bits = q15_k1_r0,
              exp_q = 15,
              exp_r = 0,
              exp_len = 17
            )

            val q15_k2_r3 =
                "1" * 15 + "0" + "11"
            runTest(
              "7: Slow qMax k=2",
              k_in = 1,
              bits = q15_k2_r3,
              exp_q = 15,
              exp_r = 3,
              exp_len = 18
            )

            val q16_k1_r0 =
                "1" * 16 + "0" + "0"
            runTest(
              "8: Error (q > qMax)",
              k_in = 0,
              bits = q16_k1_r0,
              exp_q = 0,
              exp_r = 0,
              exp_len = 0,
              exp_err = true
            )

            runTest(
              "9: Fast k=1, q=0 (r=1)",
              k_in = 0,
              bits = "01",
              exp_q = 0,
              exp_r = 1,
              exp_len = 2
            )

            runTest(
              "10: Fast k=2, q=0 (r=2)",
              k_in = 1,
              bits = "010",
              exp_q = 0,
              exp_r = 2,
              exp_len = 3
            )

            runTest(
              "11: Fast k=1, q=4 (6-bit)",
              k_in = 0,
              bits = "111101",
              exp_q = 4,
              exp_r = 1,
              exp_len = 6
            )

            runTest(
              "12: Fast k=2, q=3 (6-bit)",
              k_in = 1,
              bits = "111011",
              exp_q = 3,
              exp_r = 3,
              exp_len = 6
            )
            println("--- DecodeUnit_GR All test cases passed ---")
        }
    }
}

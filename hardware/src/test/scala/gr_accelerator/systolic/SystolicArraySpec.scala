package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers

import gr_accelerator.common._

class SystolicArraySpec extends AnyFreeSpec with Matchers with ChiselSim {
    val testSAParams = SystolicArrayParams(N = 4, weightWidth = 4)
    implicit val peParams: PEParams = PEParams.default

    "SystolicArray (4x4)" - {

        "should correct load weights and compute matmul" in {
            simulate(new SystolicArray(testSAParams, peParams)) { dut =>
                val N = 4
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)

                println("--- [SystolicArray] Start Test (4x4) ---")
                val weights = Array.fill(N, N)(1)
                val act_vec = Array(1, 2, 3, 4)
                println("[Test] Loading Weights...")
                dut.io.ctrl_load_en.poke(true.B)
                for (r <- (0 until N).reverse) {
                    for (c <- 0 until N) {
                        dut.io.in_weight(c).poke(weights(r)(c).U)
                        dut.io.in_zp(c).poke(0.U)
                        dut.io.in_scale(c).poke(1.U)
                    }
                    dut.clock.step(1)
                }
                dut.io.ctrl_load_en.poke(false.B)
                println("[Test] Weights Loaded.")
                println("[Test] Streaming Activations...")
                for (c <- 0 until N) dut.io.in_sum(c).poke(0.S)
                val totalCycles = 15
                val capturedOutput = Array.fill(N)(0)

                for (cycle <- 0 until totalCycles) {
                    for (r <- 0 until N) {
                        if (cycle == r) {
                            dut.io.in_act(r).poke(act_vec(r).S)
                        } else {
                            dut.io.in_act(r).poke(0.S)
                        }
                    }

                    if (cycle > 0) {
                        for (c <- 0 until N) {
                            val out = dut.io.out_sum(c).peek().litValue.toInt
                            if (out != 0) {
                                println(
                                  s"   [Cycle $cycle] Col $c Output: $out"
                                )
                                capturedOutput(c) = out
                            }
                        }
                    }

                    dut.clock.step(1)
                }
                val expectedSum = 10 // 1+2+3+4
                println(s"[Test] Captured: ${capturedOutput.mkString(",")}")

                for (c <- 0 until N) {
                    assert(
                      capturedOutput(c) == expectedSum,
                      s"Col $c expected $expectedSum but got ${capturedOutput(c)}"
                    )
                }
                println("[Test] All checks passed!")
            }
        }
    }
}

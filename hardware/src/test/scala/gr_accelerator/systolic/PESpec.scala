package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers

import gr_accelerator.common._

class PESpec extends AnyFreeSpec with Matchers with ChiselSim {
    implicit val p: PEParams = PEParams.default

    "PE (Weight Stationary, Streaming)" - {
        "should correctly LOAD weights (Shift Mode)" in {
            simulate(new PE(p)) { dut =>
                println("--- [PESpec] Testing Load/Shift Mode ---")

                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)
                dut.io.ctrl_load_en.poke(true.B)
                val w_val = 5
                val zp_val = 2
                val scale_val = 10

                dut.io.in_weight.poke(w_val.U)
                dut.io.in_zp.poke(zp_val.U)
                dut.io.in_scale.poke(scale_val.U)
                dut.clock.step(1)
                dut.io.out_weight.expect(w_val.U)
                dut.io.out_zp.expect(zp_val.U)
                dut.io.out_scale.expect(scale_val.U)

                println("   Load verified: Data latched and output correctly.")
            }
        }

        "should correctly COMPUTE and FLOW data" in {
            simulate(new PE(p)) { dut =>
                println("--- [PESpec] Testing Compute/Flow Mode ---")
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)
                dut.io.ctrl_load_en.poke(true.B)
                dut.io.in_weight.poke(4.U) // Weight = 4
                dut.clock.step(1)
                dut.io.ctrl_load_en.poke(false.B)
                dut.io.out_weight.expect(4.U)
                val act_val = 3
                dut.io.in_act.poke(act_val.S) // A = 3
                dut.io.in_sum.poke(0.S)
                dut.clock.step(1)
                dut.io.out_act.expect(act_val.S)
                val sum_in_val = 10
                dut.io.in_sum.poke(sum_in_val.S)
                dut.clock.step(1)
                dut.io.out_sum.expect(22.S)

                println(
                  "   Compute verified: MAC calculation and pipeline delay are correct."
                )
            }
        }
    }
}

package gr_accelerator

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers
import scala.collection.mutable.ArrayBuffer

import gr_accelerator.common._
import gr_accelerator.decoder._
import gr_accelerator.systolic._

class TopAcceleratorCorrectSpec
    extends AnyFreeSpec
    with Matchers
    with ChiselSim {
    val P_TEST = 4
    val N_TEST = 8
    val GS_TEST = 64

    val miniParams = TopAcceleratorParams(
      P = P_TEST,
      N = N_TEST,
      groupSize = GS_TEST
    )

    implicit val p: TopAcceleratorParams = miniParams

    val hardcoded_bytes = Array(
      0x15, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0x55,
      0x55, 0x55, 0x55, 0x55, 0x40, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
    )

    assert(hardcoded_bytes.length == 24, "Hardcoded bytes length error!")

    var streamDB = Map[Int, Int]()
    var metaDB_ZP = Map[Int, Int]()
    var metaDB_Scale = Map[Int, Int]()

    for (g <- 0 until N_TEST) {
        val baseAddr = g * 24
        for ((bVal, i) <- hardcoded_bytes.zipWithIndex) {
            streamDB += (baseAddr + i) -> bVal
        }
        metaDB_ZP += g -> 8
        metaDB_Scale += g -> 1
    }

    def loadDRAM(dut: TopAccelerator): Unit = {
        for ((addr, byteVal) <- streamDB) {
            dut.io.load_stream_in.valid.poke(true.B)
            dut.io.load_stream_in.bits.addr.poke(addr.U)
            dut.io.load_stream_in.bits.data.poke(byteVal.U)
            dut.clock.step(1)
        }
        dut.io.load_stream_in.valid.poke(false.B)
        for ((g, zp) <- metaDB_ZP) {
            dut.io.load_meta_in.valid.poke(true.B)
            dut.io.load_meta_in.bits.addr.poke(g.U)
            dut.io.load_meta_in.bits.data.zero_point.poke(zp.U)
            dut.io.load_meta_in.bits.data.start_byte_addr.poke((g * 24).U)
            dut.clock.step(1)
        }
        dut.io.load_meta_in.valid.poke(false.B)
        for ((addr, scale) <- metaDB_Scale) {
            dut.io.load_scale_in.valid.poke(true.B)
            dut.io.load_scale_in.bits.addr.poke(addr.U)
            dut.io.load_scale_in.bits.data.poke(scale.U)
            dut.clock.step(1)
        }
        dut.io.load_scale_in.valid.poke(false.B)
    }

    "TopAccelerator Correctness Test" - {
        "should compute MatMul correctly (Expect 56)" in {
            simulate(new TopAccelerator(miniParams)) { dut =>
                dut.reset.poke(true.B); dut.clock.step(1);
                dut.reset.poke(false.B)
                loadDRAM(dut)

                println("--- [TopSpec] Starting Computation ---")
                dut.io.start.poke(true.B)
                dut.io.total_tiles.poke(1.U)
                dut.clock.step(1)
                dut.io.start.poke(false.B)
                val sRun = 4

                var cycles = 0
                val timeout = 2000
                var current_state = 0

                val captured_results = Array.fill(N_TEST)(-1)
                var results_valid_count = 0

                while (cycles < timeout && results_valid_count < N_TEST) {
                    val state_val = dut.io.debug_state.peek().litValue.toInt

                    if (state_val != current_state) {
                        println(
                          s"[Cycle $cycles] State Transition: $current_state -> $state_val"
                        )
                        current_state = state_val
                    }

                    if (current_state == sRun) {
                        for (r <- 0 until N_TEST) dut.io.act_in(r).poke(1.S)
                        for (c <- 0 until N_TEST) {
                            val out = dut.io.sum_out(c).peek().litValue.toInt
                            if (out > captured_results(c)) {
                                captured_results(c) = out
                            }
                        }
                    }

                    dut.clock.step(1)
                    cycles += 1
                }

                println(
                  s"--- [TopSpec] Done. Captured: ${captured_results.mkString(",")}"
                )

                val expected = 56
                for (c <- 0 until N_TEST) {
                    assert(
                      captured_results(c) == expected,
                      s"Col $c Failed! Expected $expected, Got ${captured_results(c)}"
                    )
                }
                println("--- [TopSpec] ALL CORRECT! ---")
            }
        }
    }
}

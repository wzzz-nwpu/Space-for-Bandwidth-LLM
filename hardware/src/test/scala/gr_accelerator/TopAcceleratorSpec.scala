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

class TopAcceleratorSpec extends AnyFreeSpec with Matchers with ChiselSim {
    val P_TEST = 4
    val N_TEST = 8
    val GS_TEST = 64

    val miniParams = TopAcceleratorParams(
      P = P_TEST,
      N = N_TEST,
      groupSize = GS_TEST
    )

    implicit val p: TopAcceleratorParams = miniParams
    val stream_pattern = ("00" + "01" * 64).padTo(3 * 64, '0')

    var streamDB = Map[Int, BigInt]()
    var metaDB_ZP = Map[Int, Int]()
    var metaDB_Scale = Map[Int, Int]()

    for (g <- 0 until N_TEST) {
        val baseAddr = g * 24
        val chunks = stream_pattern.grouped(64).toList
        for ((chunkStr, i) <- chunks.zipWithIndex) {
            streamDB += (baseAddr + i * 8) -> BigInt(chunkStr.reverse, 2)
        }
        metaDB_ZP += g -> 8
        metaDB_Scale += g -> 1
    }
    val act_matrix = Array.fill(N_TEST)(Array.fill(N_TEST)(1))

    def loadDRAM(dut: TopAccelerator): Unit = {
        println(s"--- [TopSpec] Starting DRAM Pre-load ---")
        for ((addr, data) <- streamDB) {
            for (b <- 0 until 8) {
                val byteVal = (data >> (b * 8)) & 0xff
                dut.io.load_stream_in.valid.poke(true.B)
                dut.io.load_stream_in.bits.addr.poke((addr + b).U)
                dut.io.load_stream_in.bits.data.poke(byteVal.U)
                dut.clock.step(1)
            }
        }
        dut.io.load_stream_in.valid.poke(false.B)
        println(s"   -> Stream Loaded")

        for ((g, zp) <- metaDB_ZP) {
            dut.io.load_meta_in.valid.poke(true.B)
            dut.io.load_meta_in.bits.addr.poke(g.U)
            dut.io.load_meta_in.bits.data.zero_point.poke(zp.U)
            dut.io.load_meta_in.bits.data.start_byte_addr.poke((g * 24).U)
            dut.clock.step(1)
        }
        dut.io.load_meta_in.valid.poke(false.B)
        println(s"   -> ZP Metadata Loaded")

        for ((addr, scale) <- metaDB_Scale) {
            dut.io.load_scale_in.valid.poke(true.B)
            dut.io.load_scale_in.bits.addr.poke(addr.U)
            dut.io.load_scale_in.bits.data.poke(scale.U)
            dut.clock.step(1)
        }
        dut.io.load_scale_in.valid.poke(false.B)
        println(s"   -> Scale Metadata Loaded")
    }

    "TopAccelerator Integration Smoke Test" - {
        "should flow data from DRAM to Output without hanging" in {
            simulate(new TopAccelerator(miniParams)) { dut =>
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)

                loadDRAM(dut)
                println(s"--- [TopSpec] Starting Inference Task ---")
                dut.io.start.poke(true.B)
                dut.io.total_tiles.poke(1.U)

                for (i <- 0 until N_TEST) dut.io.act_in(i).poke(0.S)

                dut.clock.step(1)
                dut.io.start.poke(false.B)

                var cycles = 0
                val timeout = 3000

                val sIdle = 0
                val sPrefill = 1
                val sFlip = 2
                val sLoadMeta = 3
                val sRun = 4
                val sDone = 5

                var current_state = sIdle
                var output_captured = false

                println(s"--- [TopSpec] Entering Simulation Loop ---")

                while (cycles < timeout && !output_captured) {
                    val state_val = dut.io.debug_state.peek().litValue.toInt

                    if (state_val != current_state) {
                        val state_name = state_val match {
                            case 0 => "sIdle"
                            case 1 => "sPrefill (Decoding Tile 0)"
                            case 2 => "sFlip (Buffer Swap)"
                            case 3 => "sRun (Compute & Decode Next)"
                            case 5 => "sDone"
                            case _ => "Unknown"
                        }
                        println(
                          s"[Cycle $cycles] State Transition -> $state_name"
                        )
                        current_state = state_val
                    }

                    if (current_state == sRun) {
                        for (r <- 0 until N_TEST) dut.io.act_in(r).poke(1.S)

                        var nonzero = false
                        for (c <- 0 until N_TEST) {
                            val out = dut.io.sum_out(c).peek().litValue.toInt
                            if (out != 0) {
                                print(s"$out ")
                                nonzero = true
                            }
                        }
                        if (nonzero) {
                            println(
                              s"\n[Cycle $cycles] !!! OUTPUT DETECTED !!!"
                            )
                            output_captured = true
                        }
                    }

                    dut.clock.step(1)
                    cycles += 1
                }

                if (cycles >= timeout) {
                    println(s"--- [TopSpec] TIMEOUT reached! ---")
                    fail("Simulation timed out without producing output.")
                } else {
                    println(
                      s"--- [TopSpec] SUCCESS: Data flowed through the entire system! ---"
                    )
                }
            }
        }
    }
}

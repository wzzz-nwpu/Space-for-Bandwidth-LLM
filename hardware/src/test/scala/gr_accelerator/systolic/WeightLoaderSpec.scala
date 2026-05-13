package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers
import scala.collection.mutable.Queue

import gr_accelerator.common._

class WeightLoaderSpec extends AnyFreeSpec with Matchers with ChiselSim {
    implicit val p: WeightSRAMParams = WeightSRAMParams.default

    "WeightLoader (Pipelined)" - {
        "should correctly burst-read P-wide data and push N-wide rows" in {
            simulate(new WeightLoader(p)) { dut =>
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)

                val N = p.N
                val P = p.P
                case class PendingReq(var latencyLeft: Int, data: Seq[Int])
                val sramPipe = Queue[PendingReq]()
                val baseGrp = 0 // 0 % 8 == 0

                println(
                  s"--- [WeightLoaderSpec] Start Pipelined Loading (N=$N, P=$P) ---"
                )

                dut.io.start.poke(true.B)
                dut.io.base_group_idx.poke(baseGrp.U)
                dut.clock.step(1)
                dut.io.start.poke(false.B)

                var rows_pushed = 0
                var cycles = 0
                val timeout = 200

                var req_count = 0
                val total_reqs = (N / P) * N
                while (dut.io.done.peek().litValue == 0 && cycles < timeout) {
                    var data_poked = false
                    sramPipe.foreach { req => req.latencyLeft -= 1 }
                    if (sramPipe.nonEmpty && sramPipe.front.latencyLeft == 0) {
                        val req = sramPipe.dequeue()
                        for (i <- 0 until P) {
                            dut.io.sram_read_data(i).poke(req.data(i).U)
                        }
                        data_poked = true
                    } else {
                    }

                    if (cycles >= 1 && req_count < total_reqs) {
                        val current_req_data = (0 until P).map { i =>
                            val addr =
                                dut.io.sram_read_addrs(i).peek().litValue.toInt
                            addr & 0xf
                        }
                        sramPipe.enqueue(PendingReq(2, current_req_data))
                        req_count += 1
                    }

                    if (dut.io.array_load_en.peek().litValue == 1) {
                        rows_pushed += 1
                        val currentRowIdx = rows_pushed - 1
                        val expected_val_0 =
                            ((baseGrp + 0) * p.groupSize + currentRowIdx) & 0xf
                        dut.io.array_w_in(0).expect(expected_val_0.U)
                        val expected_val_last =
                            ((baseGrp + (N - 1)) * p.groupSize + currentRowIdx) & 0xf
                        dut.io.array_w_in(N - 1).expect(expected_val_last.U)
                    }

                    dut.clock.step(1)
                    cycles += 1
                }

                println(
                  s"--- [WeightLoaderSpec] Done in $cycles cycles. Rows pushed: $rows_pushed ---"
                )
                dut.io.done.expect(true.B)
                assert(rows_pushed == N, s"Expected $N rows, got $rows_pushed")

                if (cycles < N * N) {
                    println("Performance Check: PASS (Burst mode active)")
                } else {
                    println(
                      s"Performance Check: WARNING (Took $cycles cycles, might not be fully pipelined)"
                    )
                }
            }
        }
    }
}

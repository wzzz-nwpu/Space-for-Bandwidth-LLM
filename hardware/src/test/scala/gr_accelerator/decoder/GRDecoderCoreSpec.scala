package gr_accelerator.decoder

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers
import gr_accelerator.common._

class GRDecoderCoreSpec extends AnyFreeSpec with Matchers with ChiselSim {
    def mapUnsignedToSigned(unsigned: Int): Int = {
        if (unsigned % 2 == 0) (unsigned / 2) else -(unsigned + 1) / 2
    }
    def addZeroPoint(signed: Int, zp: Int): Int = (signed + zp) & 0xf

    "GRDecoderCore" - {
        "should handle UNALIGNED memory access with Little-Endian layout" in {
            implicit val p = GRDecoderCoreParams.default
            val validByte = 0x15
            val goldenWeights = Array(7, 7, 7)
            val offset1 = 1
            val garbage1 = 0xff
            val word1_val = (BigInt(validByte) << 8) | BigInt(garbage1)

            val addr1_aligned = 6000
            val addr1_real = 6001

            val streamDB1 = Map(addr1_aligned -> word1_val)
            val metaDB1 = Map(10 -> (addr1_real, 8))

            val offset2 = 7
            var word2_val = BigInt(0)
            for (i <- 0 until 7) {
                word2_val |= (BigInt(0xaa) << (i * 8))
            }
            word2_val |= (BigInt(validByte) << 56)

            val addr2_aligned = 7000
            val addr2_real = 7007

            val streamDB2 = Map(addr2_aligned -> word2_val)
            val metaDB2 = Map(11 -> (addr2_real, 8))

            val testMetaDB = metaDB1 ++ metaDB2
            val testStreamDB = streamDB1 ++ streamDB2

            simulate(new GRDecoderCore(p, 0.U)) { dut =>
                dut.reset.poke(true.B); dut.clock.step()
                dut.reset.poke(false.B); dut.clock.step()

                val capturedWeights = Array.fill(p.groupSize)(-1)

                dut.io.start.poke(true.B)
                dut.io.group_index.poke(10.U)
                dut.clock.step(1)
                dut.io.start.poke(false.B)

                var cycles = 0
                val timeout = 2000
                var finished = false

                while (!finished && cycles < timeout) {
                    dut.io.meta_resp.valid.poke(false.B)
                    dut.io.stream_resp.valid.poke(false.B)

                    if (dut.io.meta_req.valid.peek().litValue > 0) {
                        val idx = dut.io.meta_req.addr.peek().litValue.toInt
                        val (addr, zp) = testMetaDB(idx)
                        dut.io.meta_resp.valid.poke(true.B)
                        dut.io.meta_resp.start_byte_addr.poke(addr.U)
                        dut.io.meta_resp.zero_point.poke(zp.U)
                    }

                    if (dut.io.stream_req.valid.peek().litValue > 0) {
                        val addr = dut.io.stream_req.addr.peek().litValue.toInt
                        assert(
                          addr % 8 == 0,
                          s"Core requested unaligned address $addr"
                        )

                        if (addr == addr1_aligned) {
                            dut.io.stream_resp.valid.poke(true.B)
                            dut.io.stream_resp.data.poke(testStreamDB(addr).U)
                        } else {
                            dut.io.stream_resp.valid.poke(true.B)
                            dut.io.stream_resp.data.poke(0.U) // Padding 0
                        }
                    }

                    if (dut.io.sram_write.valid.peek().litValue > 0) {
                        val wAddr = dut.io.sram_write.addr.peek().litValue.toInt
                        capturedWeights(wAddr) =
                            dut.io.sram_write.data.peek().litValue.toInt
                    }

                    if (dut.io.finished.peek().litValue > 0) finished = true
                    dut.clock.step(1)
                    cycles += 1
                }

                cycles must be < timeout
                capturedWeights(0) must be(goldenWeights(0))
                capturedWeights(1) must be(goldenWeights(1))
                capturedWeights(2) must be(goldenWeights(2))
                println(
                  s"Corrected Test (Offset=1) Passed. cycles $cycles."
                )
            }

            simulate(new GRDecoderCore(p, 0.U)) { dut =>
                dut.reset.poke(true.B); dut.clock.step()
                dut.reset.poke(false.B); dut.clock.step()

                val capturedWeights = Array.fill(p.groupSize)(-1)

                dut.io.start.poke(true.B)
                dut.io.group_index.poke(11.U)
                dut.clock.step(1)
                dut.io.start.poke(false.B)

                var cycles = 0
                val timeout = 2000
                var finished = false

                while (!finished && cycles < timeout) {
                    dut.io.meta_resp.valid.poke(false.B)
                    dut.io.stream_resp.valid.poke(false.B)

                    if (dut.io.meta_req.valid.peek().litValue > 0) {
                        val idx = dut.io.meta_req.addr.peek().litValue.toInt
                        val (addr, zp) = testMetaDB(idx)
                        dut.io.meta_resp.valid.poke(true.B)
                        dut.io.meta_resp.start_byte_addr.poke(addr.U)
                        dut.io.meta_resp.zero_point.poke(zp.U)
                    }

                    if (dut.io.stream_req.valid.peek().litValue > 0) {
                        val addr = dut.io.stream_req.addr.peek().litValue.toInt
                        if (addr == addr2_aligned) {
                            dut.io.stream_resp.valid.poke(true.B)
                            dut.io.stream_resp.data.poke(testStreamDB(addr).U)
                        } else {
                            dut.io.stream_resp.valid.poke(true.B)
                            dut.io.stream_resp.data.poke(0.U)
                        }
                    }

                    if (dut.io.sram_write.valid.peek().litValue > 0) {
                        val wAddr = dut.io.sram_write.addr.peek().litValue.toInt
                        capturedWeights(wAddr) =
                            dut.io.sram_write.data.peek().litValue.toInt
                    }

                    if (dut.io.finished.peek().litValue > 0) finished = true
                    dut.clock.step(1)
                    cycles += 1
                }

                cycles must be < timeout
                capturedWeights(0) must be(goldenWeights(0))
                println(s"Corrected Test (Offset=7) Passed. cycles $cycles.")
            }
        }
    }
}

package gr_accelerator.decoder

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers
import scala.collection.mutable.ArrayBuffer

import gr_accelerator.common._

class DecoderBankSpec extends AnyFreeSpec with Matchers with ChiselSim {
    def mapUnsignedToSigned(unsigned: Int): Int = {
        if (unsigned % 2 == 0) (unsigned / 2)
        else -(unsigned + 1) / 2
    }

    def addZeroPoint(signed: Int, zp: Int): Int = {
        (signed + zp) & 0xf
    }

    def decodeGR(bitStream: String, k: Int): (Int, Int, String) = {
        var q = 0
        var bits = bitStream
        while (bits.nonEmpty && bits.startsWith("1")) {
            q += 1; bits = bits.drop(1)
        }

        if (bits.isEmpty) return (-1, q + 1, "")
        bits = bits.drop(1)

        if (bits.length < k) return (-1, q + 1 + k, "")
        val r = if (k > 0) Integer.parseInt(bits.take(k), 2) else 0
        bits = bits.drop(k)

        ((q << k) | r, q + 1 + k, bits)
    }

    def decodeFB(bitStream: String): (Int, Int, String) = {
        if (bitStream.length < 4) return (-1, 4, "")
        val weight = Integer.parseInt(bitStream.take(4), 2)
        (weight, 4, bitStream.drop(4))
    }

    def genGoldenWeights(
        p: GRDecoderCoreParams,
        groupIndex: Int,
        metaDB: Map[Int, (Int, Int)],
        streamDB: Map[Int, BigInt]
    ): Array[Int] = {
        val (startAddr, zp) = metaDB(groupIndex)
        var fullBitStream = ""
        var currentAddr = startAddr
        val chunksToRead = (p.groupSize * 4 / 64) + 5

        for (_ <- 0 until chunksToRead) {
            val word = streamDB.getOrElse(currentAddr, BigInt(0))
            for (b <- 0 until 8) {
                val byteVal = (word >> (b * 8)) & 0xff
                val byteStr =
                    String.format("%8s", byteVal.toString(2)).replace(' ', '0')
                fullBitStream += byteStr
            }
            currentAddr += 8
        }

        val flagStr = fullBitStream.take(2)
        val flag = Integer.parseInt(flagStr, 2)
        var bits = fullBitStream.drop(2)

        val golden = Array.fill(p.groupSize)(0)
        val flag_fallback = p.grDecoderConfig.grKInWidth + 1 // 2

        if (flag == flag_fallback) {
            for (i <- 0 until p.groupSize) {
                val (weight, _, nextBits) = decodeFB(bits)
                golden(i) = weight
                bits = nextBits
            }
        } else { // GR
            val k = flag + 1
            for (i <- 0 until p.groupSize) {
                val (mapped, _, nextBits) = decodeGR(bits, k)
                val signed = mapUnsignedToSigned(mapped)
                golden(i) = addZeroPoint(signed, zp)
                bits = nextBits
            }
        }
        golden
    }

    def sliceStreamToDB(
        startAddr: Int,
        stream: String,
        chunkBytes: Int // 8 for 64-bit
    ): Map[Int, BigInt] = {
        val paddedLen = ((stream.length + 63) / 64) * 64
        val paddedStream = stream.padTo(paddedLen, '0')

        paddedStream
            .grouped(chunkBytes * 8)
            .zipWithIndex
            .map { case (chunkStr, i) =>
                val bytesStr = chunkStr.grouped(8).toList
                var word = BigInt(0)

                for ((byteStr, byteIdx) <- bytesStr.zipWithIndex) {
                    val byteVal = BigInt(byteStr, 2)
                    word |= (byteVal << (byteIdx * 8))
                }
                (startAddr + i * chunkBytes) -> word
            }
            .toMap
    }

    val pressureTestConfig = DecoderBankParams(
      coreParams = GRDecoderCoreParams.default.copy(groupSize = 128),
      P = 2
    )

    // G0: k=1, "01" -> -1 -> +ZP
    val str_G0 = "00" + "01" * 128
    // G1: Fallback, "0101" -> 5
    val str_G1 = "10" + "0101" * 128
    val str_G2 = str_G0
    val str_G3 = str_G0

    // MetaDB: (Addr, ZP)
    val metaDB_shared = Map(
      0 -> (1000, 8), // G0 -> Core 0 (Result: -1+8=7)
      1 -> (2000, 5), // G1 -> Core 1 (Result: 5)
      2 -> (3000, 7), // G2 -> Core 0 (Result: -1+7=6)
      3 -> (4000, 10) // G3 -> Core 1 (Result: -1+10=9)
    )

    val streamDB_shared =
        sliceStreamToDB(1000, str_G0, 8) ++
            sliceStreamToDB(2000, str_G1, 8) ++
            sliceStreamToDB(3000, str_G2, 8) ++
            sliceStreamToDB(4000, str_G3, 8)

    def preloadMemory(
        dut: DecoderBank,
        metaDB: Map[Int, (Int, Int)],
        streamDB: Map[Int, BigInt],
        p: DecoderBankParams
    ): Unit = {
        // Load Meta
        for ((grpId, (byteAddr, zp)) <- metaDB) {
            dut.io.load_meta.valid.poke(true.B)
            dut.io.load_meta.bits.addr.poke(grpId.U)
            dut.io.load_meta.bits.data.start_byte_addr.poke(byteAddr.U)
            dut.io.load_meta.bits.data.zero_point.poke(zp.U)
            dut.clock.step(1)
        }
        dut.io.load_meta.valid.poke(false.B)

        // Load Stream
        for ((wordAddr, wordData) <- streamDB) {
            for (b <- 0 until 8) {
                val byteVal = (wordData >> (b * 8)) & 0xff
                dut.io.load_stream.valid.poke(true.B)
                dut.io.load_stream.bits.addr.poke((wordAddr + b).U)
                dut.io.load_stream.bits.data.poke(byteVal.U)
                dut.clock.step(1)
            }
        }
        dut.io.load_stream.valid.poke(false.B)
    }

    "DecoderBank" - {
        "[PRESSURE TEST] should verify LE data loading and dispatching (P=2, N=4, gs=128)" in {
            implicit val p: DecoderBankParams = pressureTestConfig
            val golden_G0 = genGoldenWeights(
              p.coreParams,
              0,
              metaDB_shared,
              streamDB_shared
            )
            val golden_G1 = genGoldenWeights(
              p.coreParams,
              1,
              metaDB_shared,
              streamDB_shared
            )
            val golden_G2 = genGoldenWeights(
              p.coreParams,
              2,
              metaDB_shared,
              streamDB_shared
            )
            val golden_G3 = genGoldenWeights(
              p.coreParams,
              3,
              metaDB_shared,
              streamDB_shared
            )

            val golden_Core0 = golden_G0 ++ golden_G2
            val golden_Core1 = golden_G1 ++ golden_G3

            simulate(new DecoderBank(p)) { dut =>
                dut.reset.poke(true.B); dut.clock.step();
                dut.reset.poke(false.B);

                println("--- Preloading Memory ---")
                preloadMemory(dut, metaDB_shared, streamDB_shared, p)
                println("--- Preload Done ---")
                dut.clock.step(5)

                dut.io.start_req.valid.poke(true.B)
                dut.io.start_req.bits.base_group_index.poke(0.U)
                dut.io.start_req.bits.num_groups_to_decode.poke(4.U)
                dut.clock.step(1)
                dut.io.start_req.valid.poke(false.B)

                val capturedWrites = Seq.fill(p.P)(new ArrayBuffer[Int]())
                var cycles = 0
                val timeout = 2000

                while (
                  dut.io.bank_finished.peek().litValue == 0 && cycles < timeout
                ) {
                    for (i <- 0 until p.P) {
                        if (
                          dut.io.sram_write_outputs(i).valid.peek().litValue > 0
                        ) {
                            val data = dut.io
                                .sram_write_outputs(i)
                                .data
                                .peek()
                                .litValue
                                .toInt
                            capturedWrites(i) += data
                        }
                    }
                    dut.clock.step(1)
                    cycles += 1
                }

                println(s"Finished in $cycles cycles.")
                cycles must be < timeout

                // Core 0
                println(
                  s"Core 0: Captured ${capturedWrites(0).length}, Expected ${golden_Core0.length}"
                )
                capturedWrites(0).toSeq must be(golden_Core0.toSeq)

                // Core 1
                println(
                  s"Core 1: Captured ${capturedWrites(1).length}, Expected ${golden_Core1.length}"
                )
                capturedWrites(1).toSeq must be(golden_Core1.toSeq)

                println("--- DecoderBank Pressure Test Passed ---")
            }
        }

        "[MINIMAL TEST] Simple LE alignment check" in {
            val minimalConfig = DecoderBankParams(
              coreParams = GRDecoderCoreParams.default.copy(groupSize = 4),
              P = 1
            )
            implicit val p: DecoderBankParams = minimalConfig
            val mini_str = "00" + "01" * 4
            val mini_meta = Map(0 -> (100, 8)) // Addr=100, ZP=8
            val mini_stream = sliceStreamToDB(100, mini_str, 8)

            val golden = Array(7, 7, 7, 7)

            simulate(new DecoderBank(p)) { dut =>
                dut.reset.poke(true.B); dut.clock.step();
                dut.reset.poke(false.B)
                preloadMemory(dut, mini_meta, mini_stream, p)

                dut.io.start_req.valid.poke(true.B)
                dut.io.start_req.bits.base_group_index.poke(0.U)
                dut.io.start_req.bits.num_groups_to_decode.poke(1.U)
                dut.clock.step(1)
                dut.io.start_req.valid.poke(false.B)

                val captured = new ArrayBuffer[Int]()
                var cycles = 0
                while (
                  dut.io.bank_finished.peek().litValue == 0 && cycles < 200
                ) {
                    if (
                      dut.io.sram_write_outputs(0).valid.peek().litValue > 0
                    ) {
                        captured += dut.io
                            .sram_write_outputs(0)
                            .data
                            .peek()
                            .litValue
                            .toInt
                    }
                    dut.clock.step(1); cycles += 1
                }
                captured.toSeq must be(golden.toSeq)
                println("--- DecoderBank Minimal Test Passed ---")
            }
        }
    }
}

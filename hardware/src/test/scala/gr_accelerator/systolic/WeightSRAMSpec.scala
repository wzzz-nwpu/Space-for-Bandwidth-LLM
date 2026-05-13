package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.must.Matchers

import gr_accelerator.common._

class WeightSRAMSpec extends AnyFreeSpec with Matchers with ChiselSim {
    val stressParams = WeightSRAMParams(
      decoderParams = DecoderBankParams.default,
      saParams = SystolicArrayParams(N = 128)
    )
    implicit val p: WeightSRAMParams = stressParams

    def resetPorts(dut: WeightSRAM): Unit = {
        dut.io.flip.poke(false.B)
        for (i <- 0 until p.P) {
            dut.io.write_ports(i).valid.poke(false.B)
            dut.io.write_ports(i).addr.poke(0.U)
            dut.io.write_ports(i).data.poke(0.U)
            dut.io.write_ports(i).wave_index.poke(0.U)

            val safeReadAddr = i * p.groupSize
            dut.io.read_addrs(i).poke(safeReadAddr.U)
        }
    }

    def checkReadData(
        dut: WeightSRAM,
        expected: Seq[Int],
        portsToCheck: Seq[Int]
    ): Unit = {
        for (i <- portsToCheck) {
            dut.io.read_data(i).expect(expected(i).U(p.weightWidth.W))
        }
    }

    def calcLogicalAddr(
        bankIndex: Int,
        waveIndex: Int,
        localOffset: Int
    ): Int = {
        val groupId = (waveIndex * p.P) + bankIndex
        val logicalAddr = (groupId * p.groupSize) + localOffset
        logicalAddr
    }

    "WeightSRAM (P=8, N=128) " - {
        "should correctly write to Bank A using wave_index and read back" in {
            simulate(new WeightSRAM(p)) { dut =>
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)
                resetPorts(dut)
                dut.io.flip.poke(false.B)
                dut.io.write_ports(0).valid.poke(true.B)
                dut.io.write_ports(0).addr.poke(5.U)
                dut.io.write_ports(0).data.poke(0xa.U) // 10
                dut.io.write_ports(0).wave_index.poke(0.U)
                dut.io.write_ports(1).valid.poke(true.B)
                dut.io.write_ports(1).addr.poke(10.U)
                dut.io.write_ports(1).data.poke(0xb.U) // 11
                dut.io.write_ports(1).wave_index.poke(1.U)
                dut.clock.step(1)
                resetPorts(dut)
                dut.io.flip.poke(true.B)

                val logicalAddr0 = calcLogicalAddr(
                  bankIndex = 0,
                  waveIndex = 0,
                  localOffset = 5
                ) // 5
                val logicalAddr1 = calcLogicalAddr(
                  bankIndex = 1,
                  waveIndex = 1,
                  localOffset = 10
                ) // 4618

                for (i <- 0 until p.P) {
                    if (i == 0) dut.io.read_addrs(0).poke(logicalAddr0.U)
                    else if (i == 1) dut.io.read_addrs(1).poke(logicalAddr1.U)
                    else dut.io.read_addrs(i).poke((i * p.groupSize).U)
                }
                dut.clock.step(1)
                dut.clock.step(1)
                val expectedData = Array.fill(p.P)(0)
                expectedData(0) = 0xa // 10
                expectedData(1) = 0xb // 11
                checkReadData(dut, expectedData.toSeq, portsToCheck = Seq(0, 1))
            }
        }

        "should correctly write to Bank B in parallel and read back" in {
            simulate(new WeightSRAM(p)) { dut =>
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)
                resetPorts(dut)
                dut.io.flip.poke(true.B)
                val waveIdx = 2
                val goldenData = (1 to 8).toSeq // [1, 2, ... 8]

                for (i <- 0 until p.P) {
                    dut.io.write_ports(i).valid.poke(true.B)
                    dut.io.write_ports(i).addr.poke(i.U)
                    dut.io.write_ports(i).data.poke(goldenData(i).U)
                    dut.io.write_ports(i).wave_index.poke(waveIdx.U)
                }
                dut.clock.step(1)
                resetPorts(dut)
                dut.io.flip.poke(false.B)

                val logicalAddrs = (0 until p.P).map { i =>
                    calcLogicalAddr(
                      bankIndex = i,
                      waveIndex = waveIdx,
                      localOffset = i
                    )
                }

                for (i <- 0 until p.P) {
                    dut.io.read_addrs(i).poke(logicalAddrs(i).U)
                }
                dut.clock.step(2)
                checkReadData(dut, goldenData, portsToCheck = (0 until p.P))
            }
        }

        "should handle simultaneous read (Bank A) and write (Bank B)" in {
            simulate(new WeightSRAM(p)) { dut =>
                dut.reset.poke(true.B)
                dut.clock.step(1)
                dut.reset.poke(false.B)
                resetPorts(dut)

                dut.io.flip.poke(false.B)
                dut.io.write_ports(0).valid.poke(true.B)
                dut.io.write_ports(0).addr.poke(100.U)
                dut.io.write_ports(0).data.poke(0x7.U)
                dut.io.write_ports(0).wave_index.poke(0.U)
                dut.clock.step(1)
                resetPorts(dut)
                dut.io.flip.poke(true.B)

                val logicalAddrA = calcLogicalAddr(
                  bankIndex = 0,
                  waveIndex = 0,
                  localOffset = 100
                )
                for (i <- 0 until p.P) {
                    if (i == 0) dut.io.read_addrs(0).poke(logicalAddrA.U)
                    else dut.io.read_addrs(i).poke((i * p.groupSize).U)
                }

                dut.io.write_ports(1).valid.poke(true.B)
                dut.io.write_ports(1).addr.poke(200.U)
                dut.io.write_ports(1).data.poke(0x9.U)
                dut.io.write_ports(1).wave_index.poke(0.U)

                dut.clock.step(2)
                checkReadData(
                  dut,
                  Seq(0x7, 0, 0, 0, 0, 0, 0, 0),
                  portsToCheck = Seq(0)
                )
                resetPorts(dut)
                dut.io.flip.poke(false.B)

                val logicalAddrB = calcLogicalAddr(
                  bankIndex = 1,
                  waveIndex = 0,
                  localOffset = 200
                )
                dut.io.read_addrs(1).poke(logicalAddrB.U)

                dut.clock.step(2)

                checkReadData(
                  dut,
                  Seq(0, 0x9, 0, 0, 0, 0, 0, 0),
                  portsToCheck = Seq(1)
                )
            }
        }
    }

    "[STRESS TEST] should handle a full, parallel, multi-wave load" in {

        simulate(new WeightSRAM(p)) { dut =>
            dut.reset.poke(true.B)
            dut.clock.step(1)
            dut.reset.poke(false.B)
            resetPorts(dut)

            val numWaves = p.bankDepth / p.groupSize // 2048 / 512 = 4
            val timeout = p.bankDepth + 100 // 2048 + 100 = 2148

            println("--- [Stress Test] Pre-loading Bank B ---")
            dut.io.flip.poke(true.B)

            dut.io.write_ports(0).valid.poke(true.B)
            dut.io.write_ports(0).addr.poke(0.U)
            dut.io.write_ports(0).data.poke(0xa.U)
            dut.io.write_ports(0).wave_index.poke(0.U)

            dut.io.write_ports(1).valid.poke(true.B)
            dut.io.write_ports(1).addr.poke(511.U)
            dut.io.write_ports(1).data.poke(0xf.U)
            dut.io.write_ports(1).wave_index.poke(3.U)

            dut.clock.step(1)
            resetPorts(dut)

            println(
              s"--- [Stress Test] Starting simultaneous Read(B)/Write(A) for ${p.bankDepth} cycles ---"
            )
            dut.io.flip.poke(false.B)

            var readCycleCounter = 0

            for (cycle <- 0 until p.bankDepth) {
                val current_wave = cycle / p.groupSize
                val current_addr = cycle % p.groupSize

                for (i <- 0 until p.P) {
                    val write_data: Int =
                        ((current_wave & 0x3) << 2) | (i & 0x3)

                    dut.io.write_ports(i).valid.poke(true.B)
                    dut.io.write_ports(i).addr.poke(current_addr.U)
                    dut.io.write_ports(i).data.poke(write_data.U)
                    dut.io.write_ports(i).wave_index.poke(current_wave.U)
                }

                if (readCycleCounter == 0) {
                    val logicalAddrA = calcLogicalAddr(0, 0, 0)
                    dut.io.read_addrs(0).poke(logicalAddrA.U)
                } else if (readCycleCounter == 5) {
                    val logicalAddrF = calcLogicalAddr(1, 3, 511)
                    dut.io.read_addrs(1).poke(logicalAddrF.U)
                }

                if (readCycleCounter == 2) {
                    dut.io.read_data(0).expect(0xa.U(p.weightWidth.W))
                } else if (readCycleCounter == 7) {
                    dut.io.read_data(1).expect(0xf.U(p.weightWidth.W))
                }

                dut.clock.step(1)
                readCycleCounter = (readCycleCounter + 1) % 10
            }

            println("--- [Stress Test] Write(A) complete ---")
            resetPorts(dut)
            dut.clock.step(2)

            println("--- [Stress Test] Flipping buffers, verifying Bank A ---")
            dut.io.flip.poke(true.B)
            val logicalAddr_A0 = calcLogicalAddr(0, 0, 0)
            dut.io.read_addrs(0).poke(logicalAddr_A0.U)
            dut.clock.step(2)
            val expected_A0: Int = ((0 & 0x3) << 2) | (0 & 0x3)
            dut.io.read_data(0).expect(expected_A0.U(p.weightWidth.W))
            val logicalAddr_A_last = calcLogicalAddr(7, 3, 511)
            dut.io.read_addrs(7).poke(logicalAddr_A_last.U)
            dut.clock.step(2)
            val expected_A_last: Int =
                ((3 & 0x3) << 2) | (7 & 0x3) // 0xC | 0x3 = 15 (0xF)
            dut.io.read_data(7).expect(expected_A_last.U(p.weightWidth.W))
            val logicalAddr_A_mid = calcLogicalAddr(3, 1, 100)
            dut.io.read_addrs(3).poke(logicalAddr_A_mid.U)
            dut.clock.step(2)
            val expected_A_mid: Int =
                ((1 & 0x3) << 2) | (3 & 0x3) // 0x4 | 0x3 = 7
            dut.io.read_data(3).expect(expected_A_mid.U(p.weightWidth.W))

            println("--- [Stress Test] Bank A verification PASSED ---")
        }
    }
}

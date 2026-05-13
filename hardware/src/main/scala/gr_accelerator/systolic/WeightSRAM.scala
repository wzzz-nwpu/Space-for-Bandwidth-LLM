package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import gr_accelerator.common._

class WeightSRAMIO(val p: WeightSRAMParams) extends Bundle {
    val flip = Input(Bool())
    val write_ports = Input(
      Vec(
        p.P,
        new Bundle {
            val valid = Bool()
            val addr = UInt(p.sramAddrWidth.W) // 0..511
            val data = UInt(p.weightWidth.W) // 4-bit
            val wave_index =
                UInt(log2Ceil((p.totalWeights / p.groupSize) / p.P + 1).W)
        }
      )
    )

    val read_addrs = Input(
      Vec(p.P, UInt(p.saReadAddrWidth.W))
    )
    val read_data = Output(Vec(p.P, UInt(p.weightWidth.W)))
}

class WeightSRAM(val p: WeightSRAMParams) extends Module {
    val io = IO(new WeightSRAMIO(p))
    val bank_a =
        Seq.fill(p.numBanks)(SyncReadMem(p.bankDepth, UInt(p.weightWidth.W)))
    val bank_b =
        Seq.fill(p.numBanks)(SyncReadMem(p.bankDepth, UInt(p.weightWidth.W)))

    for (i <- 0 until p.P) {
        when(io.write_ports(i).valid) {
            // bank_addr (0..2047)
            val bank_addr = (io.write_ports(i).wave_index * p.groupSize.U) +
                io.write_ports(i).addr

            when(io.flip) {
                bank_b(i).write(bank_addr, io.write_ports(i).data)
            }.otherwise {
                bank_a(i).write(bank_addr, io.write_ports(i).data)
            }
        }
    }
    val read_data_wires = Wire(Vec(p.P, UInt(p.weightWidth.W)))

    for (i <- 0 until p.P) {
        val logical_addr = io.read_addrs(i)
        val wave_index = logical_addr / (p.groupSize * p.P).U
        val local_offset = logical_addr % p.groupSize.U
        val physical_addr = (wave_index * p.groupSize.U) + local_offset

        val group_id = logical_addr / p.groupSize.U
        assert(
          group_id % p.P.U === i.U,
          "WeightSRAM Access Violation: Port mismatch!"
        )

        val data_from_a = bank_a(i).read(physical_addr, true.B)
        val data_from_b = bank_b(i).read(physical_addr, true.B)

        read_data_wires(i) := Mux(io.flip, data_from_a, data_from_b)
    }
    io.read_data := RegNext(read_data_wires)
}

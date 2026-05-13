package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import gr_accelerator.common._

class MetaSRAMIO(val p: MetaSRAMParams) extends Bundle {

    val flip = Input(Bool())
    val zp_write_ports = Input(
      Vec(
        p.P,
        new Bundle {
            val valid = Bool()
            val zp = UInt(p.zpWidth.W)
            val wave_index = UInt(8.W)
        }
      )
    )

    val scale_write_port = Input(new Bundle {
        val valid = Bool()
        val addr = UInt(p.addrWidth.W)
        val data = UInt(p.scaleWidth.W)
    })

    val read_addr = Input(UInt(p.addrWidth.W))
    val read_zp = Output(UInt(p.zpWidth.W))
    val read_scale = Output(UInt(p.scaleWidth.W))
}

class MetaSRAMBuffer(val p: MetaSRAMParams = MetaSRAMParams.default)
    extends Module {
    val io = IO(new MetaSRAMIO(p))

    val zp_mem_A = SyncReadMem(p.N, UInt(p.zpWidth.W))
    val scale_mem_A = SyncReadMem(p.N, UInt(p.scaleWidth.W))

    val zp_mem_B = SyncReadMem(p.N, UInt(p.zpWidth.W))
    val scale_mem_B = SyncReadMem(p.N, UInt(p.scaleWidth.W))

    // io.flip = false => active_bank_is_B = false
    // io.flip = true  => active_bank_is_B = true
    val active_bank_is_B = io.flip

    for (i <- 0 until p.P) {
        val port = io.zp_write_ports(i)
        val write_addr = (port.wave_index * p.P.U) + i.U

        when(port.valid) {
            when(!active_bank_is_B) {
                zp_mem_A.write(write_addr, port.zp)
            }.otherwise {
                zp_mem_B.write(write_addr, port.zp)
            }
        }
    }
    when(io.scale_write_port.valid) {
        val addr = io.scale_write_port.addr
        val data = io.scale_write_port.data

        when(!active_bank_is_B) {
            scale_mem_A.write(addr, data)
        }.otherwise {
            scale_mem_B.write(addr, data)
        }
    }

    val read_addr_reg = RegNext(io.read_addr)
    val zp_out_A = zp_mem_A.read(io.read_addr)
    val scale_out_A = scale_mem_A.read(io.read_addr)

    val zp_out_B = zp_mem_B.read(io.read_addr)
    val scale_out_B = scale_mem_B.read(io.read_addr)

    io.read_zp := Mux(active_bank_is_B, zp_out_A, zp_out_B)
    io.read_scale := Mux(active_bank_is_B, scale_out_A, scale_out_B)

    // DEBUG:Monitoring
    for (i <- 0 until p.P) {
        when(io.zp_write_ports(i).valid) {
            val target_bank = Mux(!active_bank_is_B, 0.U, 1.U)
            printf(
              p"[MetaSRAM] Write Port $i: ZP=${io.zp_write_ports(i).zp} into Bank $target_bank (0=A, 1=B) (Flip=${io.flip})\n"
            )
        }
    }

    val prev_read_addr = RegNext(io.read_addr)
    when(io.read_addr =/= prev_read_addr) {
        val source_bank = Mux(active_bank_is_B, 0.U, 1.U)
        printf(
          p"[MetaSRAM] Read Req: Addr=${io.read_addr} from Bank $source_bank (0=A, 1=B) (Flip=${io.flip})\n"
        )
    }

    val prev_read_addr_d = RegNext(prev_read_addr)
    val addr_changed_d = RegNext(io.read_addr =/= prev_read_addr)
    when(addr_changed_d) {
        printf(p"[MetaSRAM] Read Data: ZP=${io.read_zp}\n")
    }
}

package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import gr_accelerator.common._


class MetadataLoaderIO(val p: MetaSRAMParams) extends Bundle {
    val start = Input(Bool())
    val done = Output(Bool())
    val base_group_idx = Input(UInt(p.addrWidth.W))

    val sram_read_addr = Output(UInt(p.addrWidth.W))
    val sram_read_zp = Input(UInt(p.zpWidth.W))
    val sram_read_scale = Input(UInt(p.scaleWidth.W))

    val array_zp_out = Output(Vec(p.N, UInt(p.zpWidth.W)))
    val array_scale_out = Output(Vec(p.N, UInt(p.scaleWidth.W)))
}

class MetadataLoader(val p: MetaSRAMParams) extends Module {
    val io = IO(new MetadataLoaderIO(p))
    val SRAM_LATENCY = 1

    object State extends ChiselEnum {
        val sIdle, sBurst, sDrain, sDone = Value
    }
    val state = RegInit(State.sIdle)

    val req_idx = RegInit(0.U(log2Ceil(p.N).W))
    val resp_idx = RegInit(0.U(log2Ceil(p.N).W))


    val inflight_cnt = RegInit(0.U(log2Ceil(p.N + SRAM_LATENCY + 1).W))

    val zp_buffer = Reg(Vec(p.N, UInt(p.zpWidth.W)))
    val scale_buffer = Reg(Vec(p.N, UInt(p.scaleWidth.W)))


    io.done := false.B
    io.sram_read_addr := io.base_group_idx

    io.array_zp_out := zp_buffer
    io.array_scale_out := scale_buffer

    switch(state) {
        is(State.sIdle) {
            when(io.start) {
                state := State.sBurst
                req_idx := 0.U
                resp_idx := 0.U
                inflight_cnt := 0.U
            }
        }

        is(State.sBurst) {
            io.sram_read_addr := io.base_group_idx + req_idx
            when(req_idx === (p.N - 1).U) {
                state := State.sDrain
            }.otherwise {
                req_idx := req_idx + 1.U
            }
        }

        is(State.sDrain) {
            when(inflight_cnt === 0.U) {
                state := State.sDone
            }
        }

        is(State.sDone) {
            io.done := true.B
            when(!io.start) {
                state := State.sIdle
            }
        }
    }

    val req_valid = (state === State.sBurst)
    val data_valid = ShiftRegister(req_valid, SRAM_LATENCY, false.B, true.B)

    when(req_valid && !data_valid) {
        inflight_cnt := inflight_cnt + 1.U
    }.elsewhen(!req_valid && data_valid) {
        inflight_cnt := inflight_cnt - 1.U
    }.otherwise {
        inflight_cnt := inflight_cnt
    }

    when(data_valid) {
        zp_buffer(resp_idx) := io.sram_read_zp
        scale_buffer(resp_idx) := io.sram_read_scale

        resp_idx := resp_idx + 1.U
    }
}

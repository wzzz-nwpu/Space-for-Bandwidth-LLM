package gr_accelerator

import chisel3._
import chisel3.util._

import gr_accelerator.common._
import gr_accelerator.decoder._
import gr_accelerator.systolic._

class TopAcceleratorIO(val p: TopAcceleratorParams) extends Bundle {
    val start = Input(Bool())
    val done = Output(Bool())
    val total_tiles = Input(UInt(32.W))
    val load_stream_in = Flipped(Decoupled(new Bundle {
        val addr = UInt(p.decoderParams.coreParams.streamAddrWidth.W)
        val data = UInt(8.W)
    }))

    val load_meta_in = Flipped(Decoupled(new Bundle {
        val addr = UInt(log2Ceil(p.decoderParams.metaSramDepth).W)
        val data = Input(p.decoderParams.metaDataType)
    }))

    val load_scale_in = Flipped(Decoupled(new Bundle {
        val addr = UInt(p.metaSramParams.addrWidth.W)
        val data = UInt(p.peParams.scaleWidth.W)
    }))

    val act_in = Input(Vec(p.N, SInt(p.peParams.actWidth.W)))
    val sum_out = Output(Vec(p.N, SInt(p.peParams.accWidth.W)))
    val debug_state = Output(UInt(4.W))
}

class TopAccelerator(val p: TopAcceleratorParams) extends Module {
    val io = IO(new TopAcceleratorIO(p))
    val decoderBank = Module(new DecoderBank(p.decoderParams))
    val weightSRAM = Module(new WeightSRAM(p.weightSramParams))
    val metaSRAM = Module(new MetaSRAMBuffer(p.metaSramParams))
    val weightLoader = Module(new WeightLoader(p.weightSramParams))
    val metaLoader = Module(new MetadataLoader(p.metaSramParams))
    val systolicArray = Module(new SystolicArray(p.saParams, p.peParams))

    // Stream Load -> DecoderBank
    decoderBank.io.load_stream <> io.load_stream_in

    // Meta Load -> DecoderBank
    decoderBank.io.load_meta <> io.load_meta_in

    // Scale Load -> MetaSRAMBuffer
    io.load_scale_in.ready := true.B
    metaSRAM.io.scale_write_port.valid := io.load_scale_in.valid
    metaSRAM.io.scale_write_port.addr := io.load_scale_in.bits.addr
    metaSRAM.io.scale_write_port.data := io.load_scale_in.bits.data

    weightSRAM.io.write_ports := decoderBank.io.sram_write_outputs
    metaSRAM.io.zp_write_ports := decoderBank.io.meta_write_outputs
    weightSRAM.io.read_addrs := weightLoader.io.sram_read_addrs
    weightLoader.io.sram_read_data := weightSRAM.io.read_data
    metaSRAM.io.read_addr := metaLoader.io.sram_read_addr
    metaLoader.io.sram_read_zp := metaSRAM.io.read_zp
    metaLoader.io.sram_read_scale := metaSRAM.io.read_scale

    systolicArray.io.in_weight := weightLoader.io.array_w_in
    systolicArray.io.ctrl_load_en := weightLoader.io.array_load_en
    systolicArray.io.in_zp := metaLoader.io.array_zp_out
    systolicArray.io.in_scale := metaLoader.io.array_scale_out
    systolicArray.io.in_sum := VecInit(Seq.fill(p.N)(0.S))
    systolicArray.io.in_act := io.act_in
    io.sum_out := systolicArray.io.out_sum

    object State extends ChiselEnum {
        val sIdle, sPrefill, sFlip, sLoadMeta, sRun, sDone = Value
    }
    val state = RegInit(State.sIdle)
    val tile_cnt = RegInit(0.U(32.W))
    val flip_reg = RegInit(false.B)
    val drain_cnt = RegInit(0.U(8.W))
    val wl_done_latched = RegInit(false.B)
    val db_done_latched = RegInit(false.B)

    decoderBank.io.start_req.valid := false.B
    decoderBank.io.start_req.bits.base_group_index := 0.U
    decoderBank.io.start_req.bits.num_groups_to_decode := (p.N).U
    weightLoader.io.start := false.B读
    weightLoader.io.base_group_idx := 0.U

    // MetaLoader
    metaLoader.io.start := false.B
    metaLoader.io.base_group_idx := 0.U
    weightSRAM.io.flip := flip_reg
    metaSRAM.io.flip := flip_reg

    io.done := false.B
    io.debug_state := state.asUInt

    switch(state) {
        is(State.sIdle) {
            when(io.start) {
                tile_cnt := 0.U
                flip_reg := false.B
                decoderBank.io.start_req.valid := true.B
                decoderBank.io.start_req.bits.base_group_index := 0.U

                state := State.sPrefill
                // printf("[Top] Start -> sPrefill (Decoding Tile 0)\n")
            }
        }

        is(State.sPrefill) {
            when(decoderBank.io.bank_finished) {
                state := State.sFlip
                // printf("[Top] Prefill Done -> sFlip\n")
            }
        }

        is(State.sFlip) {
            flip_reg := !flip_reg
            val next_tile_cnt = tile_cnt + 1.U
            tile_cnt := next_tile_cnt

            wl_done_latched := false.B
            db_done_latched := false.B
            drain_cnt := 0.U

            metaLoader.io.start := true.B

            when(next_tile_cnt === io.total_tiles) {
                state := State.sLoadMeta
            }.otherwise {
                decoderBank.io.start_req.valid := true.B
                decoderBank.io.start_req.bits.base_group_index := next_tile_cnt * p.N.U
                state := State.sLoadMeta
            }
        }

        is(State.sLoadMeta) {
            when(decoderBank.io.bank_finished) { db_done_latched := true.B }
            when(metaLoader.io.done) {
                weightLoader.io.start := true.B
                state := State.sRun
                // printf("[Top] Meta Loaded -> sRun (Start WeightLoader)\n")
            }
        }

        is(State.sRun) {
            when(weightLoader.io.done) { wl_done_latched := true.B }
            when(tile_cnt === io.total_tiles) {
                when(drain_cnt < 100.U) {
                    drain_cnt := drain_cnt + 1.U
                }.otherwise {
                    db_done_latched := true.B
                }
            }.otherwise {
                when(decoderBank.io.bank_finished) { db_done_latched := true.B }
            }

            when(wl_done_latched && db_done_latched) {
                when(tile_cnt === io.total_tiles) {
                    state := State.sDone
                }.otherwise {
                    state := State.sFlip
                }
            }
        }

        is(State.sDone) {
            io.done := true.B
            when(!io.start) {
                state := State.sIdle
            }
        }
    }
}

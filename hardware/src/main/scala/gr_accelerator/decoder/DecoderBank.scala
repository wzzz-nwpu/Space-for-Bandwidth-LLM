package gr_accelerator.decoder

import chisel3._
import chisel3.util._
import gr_accelerator.common._

class MetaReqPayload(val p: GRDecoderCoreParams) extends Bundle {
    val addr = UInt(p.metaGroupIndexWidth.W)
}
class StreamReqPayload(val p: GRDecoderCoreParams) extends Bundle {
    val addr = UInt(p.streamAddrWidth.W)
}

class DecoderBankIO(val p: DecoderBankParams) extends Bundle {
    val start_req = Flipped(Decoupled(new Bundle {
        val base_group_index = UInt(p.coreParams.metaGroupIndexWidth.W)
        val num_groups_to_decode = UInt(p.coreParams.metaGroupIndexWidth.W)
    }))

    val bank_finished = Output(Bool())

    val load_meta = Flipped(Decoupled(new Bundle {
        val addr = UInt(log2Ceil(p.metaSramDepth).W)
        val data = Input(p.metaDataType)
    }))

    val load_stream = Flipped(Decoupled(new Bundle {
        val addr = UInt(p.coreParams.streamAddrWidth.W)
        val data = UInt(8.W)
    }))

    val sram_write_outputs = Output(
      Vec(
        p.P,
        new Bundle {
            val valid = Bool()
            val addr = UInt(p.coreParams.outputSramAddrWidth.W)
            val data = UInt(p.coreParams.weightWidth.W)
            val wave_index = UInt(8.W)
        }
      )
    )

    val meta_write_outputs = Output(
      Vec(
        p.P,
        new Bundle {
            val valid = Bool()
            val zp = UInt(p.coreParams.zpWidth.W)
            val wave_index = UInt(8.W)
        }
      )
    )
}


class DecoderBank(val p: DecoderBankParams) extends Module {
    val io = IO(new DecoderBankIO(p))
    val bank_cycle_count = RegInit(0.U(32.W))
    val decoders = VecInit(
      Seq.tabulate(p.P)(i => Module(new GRDecoderCore(p.coreParams, i.U)).io)
    )
    val meta_sram = Mem(p.metaSramDepth, p.metaDataType)

    val shared_cache_depth = (p.sharedCacheKBytes * 1024) / 8
    val shared_cache = Mem(shared_cache_depth, Vec(8, UInt(8.W)))

    io.load_meta.ready := true.B
    when(io.load_meta.valid) {
        meta_sram.write(io.load_meta.bits.addr, io.load_meta.bits.data)
    }

    io.load_stream.ready := true.B
    when(io.load_stream.valid) {
        val byte_addr = io.load_stream.bits.addr
        val word_idx = byte_addr >> 3
        val byte_offset = byte_addr(2, 0)
        val write_data = VecInit(Seq.fill(8)(io.load_stream.bits.data))

        val write_mask = VecInit(Seq.tabulate(8)(i => i.U === byte_offset))
        shared_cache.write(word_idx, write_data, write_mask)
    }

    val p_grp = 0 until p.P

    val meta_arb = Module(new RRArbiter(new MetaReqPayload(p.coreParams), p.P))
    val stream_arb = Module(
      new RRArbiter(new StreamReqPayload(p.coreParams), p.P)
    )

    for (i <- 0 until p.P) {
        meta_arb.io.in(i).valid := decoders(i).meta_req.valid
        meta_arb.io.in(i).bits.addr := decoders(i).meta_req.addr
        stream_arb.io.in(i).valid := decoders(i).stream_req.valid
        stream_arb.io.in(i).bits.addr := decoders(i).stream_req.addr
    }
    val meta_req_valid = meta_arb.io.out.valid
    val meta_req_addr = meta_arb.io.out.bits.addr
    val meta_req_chosen = meta_arb.io.chosen

    val meta_read_data = meta_sram(meta_req_addr)
    meta_arb.io.out.ready := true.B

    val stream_req_valid = stream_arb.io.out.valid
    val stream_req_addr = stream_arb.io.out.bits.addr
    val stream_req_chosen = stream_arb.io.chosen

    val word_idx_read = stream_req_addr >> 3
    val read_vec = shared_cache(word_idx_read)

    val stream_read_data = Cat(read_vec.reverse)

    stream_arb.io.out.ready := true.B

    object State extends ChiselEnum {
        val sIdle, sRun, sDone = Value
    }
    val state = RegInit(State.sIdle)

    val groups_decoded_per_core = RegInit(VecInit(Seq.fill(p.P)(0.U(8.W))))
    val groups_total_per_core = RegInit(VecInit(Seq.fill(p.P)(0.U(8.W))))

    val core_is_busy = RegInit(VecInit(Seq.fill(p.P)(false.B)))
    val base_idx_reg = Reg(UInt(p.coreParams.metaGroupIndexWidth.W))

    for (i <- 0 until p.P) {
        io.sram_write_outputs(i).valid := decoders(i).sram_write.valid
        io.sram_write_outputs(i).addr := decoders(i).sram_write.addr
        io.sram_write_outputs(i).data := decoders(i).sram_write.data
        io.sram_write_outputs(i).wave_index := groups_decoded_per_core(i)
    }

    for (i <- p_grp) {
        val core_won_meta = (meta_req_chosen === i.U)
        val core_won_stream = (stream_req_chosen === i.U)

        decoders(i).meta_resp.valid := meta_req_valid && core_won_meta
        decoders(i).meta_resp.start_byte_addr := Mux(
          core_won_meta,
          meta_read_data.start_byte_addr,
          0.U
        )
        decoders(i).meta_resp.zero_point := Mux(
          core_won_meta,
          meta_read_data.zero_point,
          0.U
        )

        decoders(i).stream_resp.valid := stream_req_valid && core_won_stream
        decoders(i).stream_resp.data := Mux(
          core_won_stream,
          stream_read_data,
          0.U
        )

        // DEBUG PRINTF
        // when(stream_req_valid && core_won_stream) {
        //     printf(
        //       p"[Bank] Stream RESP: Core ${i} WON. " +
        //           p"req_addr=0x${Hexadecimal(stream_req_addr)}, " +
        //           p"sent_data=0x${Hexadecimal(stream_read_data(63, 32))}...\n"
        //     )
        // }
    }

    io.bank_finished := false.B
    io.start_req.ready := false.B
    decoders.foreach(_.start := false.B)
    // decoders.foreach(_.group_index := 0.U)

    for (i <- p_grp) {
        decoders(i).group_index := base_idx_reg + (groups_decoded_per_core(
          i
        ) * p.P.U) + i.U
    }

    for (i <- p_grp) {
        io.meta_write_outputs(i).valid := decoders(i).meta_resp.valid
        io.meta_write_outputs(i).zp := decoders(i).meta_resp.zero_point
        io.meta_write_outputs(i).wave_index := groups_decoded_per_core(i)
    }

    switch(state) {
        is(State.sIdle) {
            io.start_req.ready := true.B

            when(io.start_req.valid) {
                state := State.sRun

                base_idx_reg := io.start_req.bits.base_group_index
                val num_groups = io.start_req.bits.num_groups_to_decode

                val base_per_core = num_groups / p.P.U
                val remainder = num_groups % p.P.U

                for (i <- p_grp) {
                    groups_total_per_core(i) := base_per_core + Mux(
                      i.U < remainder,
                      1.U,
                      0.U
                    )
                    groups_decoded_per_core(i) := 0.U
                    core_is_busy(i) := false.B
                }
            }
        }

        is(State.sRun) {
            for (i <- p_grp) {
                val core_has_work_left =
                    (groups_decoded_per_core(i) < groups_total_per_core(i))

                when(core_has_work_left) {
                    when(!core_is_busy(i)) {
                        core_is_busy(i) := true.B
                        decoders(i).start := true.B
                    }
                }

                when(core_is_busy(i) && decoders(i).finished) {
                    core_is_busy(i) := false.B
                    decoders(i).start := false.B
                    groups_decoded_per_core(i) := groups_decoded_per_core(
                      i
                    ) + 1.U
                }
            }
            val all_cores_finished = (
              groups_decoded_per_core
                  .zip(groups_total_per_core)
                  .map { case (decoded, total) => decoded === total }
                  .reduce(_ && _)
            )

            bank_cycle_count := bank_cycle_count + 1.U

            // printf(p"[Bank FSM] [C=${bank_cycle_count}] State: ${state} \n")
            // for (i <- 0 until p.P) {
            //     printf(
            //       p"  [Core ${i}] Busy: ${core_is_busy(i)} | " +
            //           p"Core_Finished_In: ${decoders(i).finished} | " +
            //           p"Decoded: ${groups_decoded_per_core(i)} (of ${groups_total_per_core(i)}) | " +
            //           p"Core_Start_Out: ${decoders(i).start}\n"
            //     )
            // }

            when(all_cores_finished) {
                state := State.sDone
            }
        }

        is(State.sDone) {
            io.bank_finished := true.B
            state := State.sIdle
        }
    }
}

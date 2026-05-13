package gr_accelerator.systolic

import chisel3._
import chisel3.util._

import gr_accelerator.common._

class SystolicArrayIO(val saParams: SystolicArrayParams, val peParams: PEParams)
    extends Bundle {
    val N = saParams.N

    val in_weight = Input(Vec(N, UInt(peParams.weightWidth.W)))
    val in_zp = Input(Vec(N, UInt(peParams.zpWidth.W)))
    val in_scale = Input(Vec(N, UInt(peParams.scaleWidth.W)))
    val in_sum = Input(Vec(N, SInt(peParams.accWidth.W)))
    val in_act = Input(Vec(N, SInt(peParams.actWidth.W)))
    val out_sum = Output(Vec(N, SInt(peParams.accWidth.W)))
    val ctrl_load_en = Input(Bool())
}

class SystolicArray(
    val saParams: SystolicArrayParams = SystolicArrayParams.default,
    val peParams: PEParams = PEParams.default
) extends Module {
    val io = IO(new SystolicArrayIO(saParams, peParams))
    val N = saParams.N
    val pe_grid = Seq.fill(N)(Seq.fill(N)(Module(new PE(peParams))))
    for (r <- 0 until N) {
        for (c <- 0 until N) {
            val pe = pe_grid(r)(c)
            pe.io.ctrl_load_en := io.ctrl_load_en
            if (r == 0) {
                pe.io.in_weight := io.in_weight(c)
                pe.io.in_zp := io.in_zp(c)
                pe.io.in_scale := io.in_scale(c)
                pe.io.in_sum := io.in_sum(c)
            } else {
                pe.io.in_weight := pe_grid(r - 1)(c).io.out_weight
                pe.io.in_zp := pe_grid(r - 1)(c).io.out_zp
                pe.io.in_scale := pe_grid(r - 1)(c).io.out_scale
                pe.io.in_sum := pe_grid(r - 1)(c).io.out_sum
            }

            if (c == 0) {
                pe.io.in_act := io.in_act(r)
            } else {
                pe.io.in_act := pe_grid(r)(c - 1).io.out_act
            }
        }
    }

    for (c <- 0 until N) {
        io.out_sum(c) := pe_grid(N - 1)(c).io.out_sum
    }
}

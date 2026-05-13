package gr_accelerator.systolic

import chisel3._
import chisel3.util._
import gr_accelerator.common._


class PEIO(val p: PEParams) extends Bundle {
    val in_act = Input(SInt(p.actWidth.W))
    val out_act = Output(SInt(p.actWidth.W))

    val in_sum = Input(SInt(p.accWidth.W))
    val out_sum = Output(SInt(p.accWidth.W))

    val in_weight = Input(UInt(p.weightWidth.W))
    val in_zp = Input(UInt(p.zpWidth.W))
    val in_scale = Input(UInt(p.scaleWidth.W))

    val out_weight = Output(UInt(p.weightWidth.W))
    val out_zp = Output(UInt(p.zpWidth.W))
    val out_scale = Output(UInt(p.scaleWidth.W))

    val ctrl_load_en = Input(Bool())
}

class PE(val p: PEParams = PEParams.default) extends Module {
    val io = IO(new PEIO(p))
    val reg_weight = RegInit(0.U(p.weightWidth.W))
    val reg_zp = RegInit(0.U(p.zpWidth.W))
    val reg_scale = RegInit(0.U(p.scaleWidth.W))

    val reg_act = RegInit(0.S(p.actWidth.W))
    val reg_sum = RegInit(0.S(p.accWidth.W))

    when(io.ctrl_load_en) {
        reg_weight := io.in_weight
        reg_zp := io.in_zp
        reg_scale := io.in_scale
    }

    io.out_weight := reg_weight
    io.out_zp := reg_zp
    io.out_scale := reg_scale

    reg_act := io.in_act
    io.out_act := reg_act

    val mac_res = (reg_weight.zext * reg_act)
    val sum_next = io.in_sum + mac_res

    reg_sum := sum_next
    io.out_sum := reg_sum
}

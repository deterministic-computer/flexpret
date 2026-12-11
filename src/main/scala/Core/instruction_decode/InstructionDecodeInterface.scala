package flexpret.core.instruction_decode

import Core.FlexpretConstants.{IMM_WI, MEM_RD_WI, NPC_WI, OP1_WI, OP2_WI, REG_ADDR_BITS, RS1_WI, RS2_WI}
import chisel3.{Bits, Bool, Bundle, Input, Output, Reg, UInt, Vec, Wire, fromIntToWidth}
import flexpret.core.FlexpretConfiguration

class IDStageIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // Incoming data from Instruction Fetch
  val in = new Bundle {
    val tid = Input(UInt(conf.threadBits.W))
    val pc = Input(UInt(32.W)) // alu op1, exception address
    val pc4 = Input(UInt(32.W)) // rd for JAL*
    val inst = Input(UInt(32.W)) // decoded by control unit
  }

  // data from register file
  val rs1_value = Input(UInt(32.W))
  val rs2_value = Input(UInt(32.W))

  // from Control
  val control_in  = new Bundle {
    val dec_rs1_sel     = Input(UInt(RS1_WI.W))
    val dec_rs2_sel     = Input(UInt(RS2_WI.W))
    val dec_imm_sel     = Input(UInt(IMM_WI.W))
    val dec_op1_sel     = Input(UInt(OP1_WI.W))
    val dec_op2_sel     = Input(UInt(OP2_WI.W))
  }

  val exe_in = new Bundle {
    val exe_rd_data = Input(UInt(32.W))
    val mem_rd_data = Input(UInt(32.W))
    val wb_rd_data = Input(UInt(32.W))
  }

  val control_out = new Bundle {
    val dec_tid = Output(UInt(conf.threadBits.W))
    val dec_inst = Output(UInt(32.W))
  }

  // Output towards Exec Stage – grouped into a sub‑bundle
    val out = new Bundle {
    // Sub‑bundle containing all signals that flow to the Execute stage
    class ExOutBundle extends Bundle {
      val exe_reg_pc      = Output(UInt(32.W))
      val exe_reg_pc4     = Output(UInt(32.W))
      val dec_op1         = Output(UInt(32.W))
      val dec_op2         = Output(UInt(32.W))
      val exe_reg_rd_addr = Output(UInt(REG_ADDR_BITS.W))
      val dec_csr_addr    = Output(UInt(12.W))
      val dec_csr_data    = Output(UInt(32.W))
      val dec_rs1_data    = Output(UInt(32.W))
      val dec_rs2_data    = Output(UInt(32.W))
      val dec_inst        = Output(UInt(32.W))
      val dec_tid         = Output(UInt(conf.threadBits.W))
    }
    val ex = new ExOutBundle
  }
}
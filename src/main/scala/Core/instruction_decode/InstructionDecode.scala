package flexpret.core.instruction_decode

import Core.FlexpretConstants.{ADDR_ISPM_BITS, ADDR_ISPM_VAL, ADDR_PC_INIT, IMM_B, IMM_I, IMM_J, IMM_S, IMM_U, IMM_Z, NPC_BRJMP, NPC_CSR, NPC_PLUS4, OP1_PC, OP1_RS1, OP2_IMM, OP2_RS2, REG_ADDR_BITS, RS1_EXE, RS1_MEM, RS1_WB, RS2_EXE, RS2_MEM, RS2_WB}
import chisel3._
import chisel3.util._
import flexpret.core.FlexpretConfiguration

class InstructionDecode(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new IDStageIO())

  val dec_reg_inst = RegNext(io.in.inst)
  val dec_reg_pc = RegNext(io.in.pc)
  val dec_reg_pc4 = RegNext(io.in.pc4)
  val dec_reg_tid = RegNext(io.in.tid)

  val dec_rs1_data = Wire(Bits())
  val dec_rs2_data = Wire(Bits())

  if (conf.bypassing) {
    dec_rs1_data := MuxLookup(io.control_in.dec_rs1_sel, io.rs1_value)(Seq(
      RS1_EXE -> io.exe_in.exe_rd_data,
      RS1_MEM -> io.exe_in.mem_rd_data,
      RS1_WB -> io.exe_in.wb_rd_data //,
      //RS1_DEC -> regfile_rs1_data //FIXME: causes chisel verilog bug
    ))
    dec_rs2_data := MuxLookup(io.control_in.dec_rs2_sel, io.rs2_value)(Seq(
      RS2_EXE -> io.exe_in.exe_rd_data,
      RS2_MEM -> io.exe_in.mem_rd_data,
      RS2_WB -> io.exe_in.wb_rd_data //,
      //RS2_DEC -> regfile_rs2_data //FIXME: causes chisel verilog bug
    ))
  } else {
    dec_rs1_data := io.rs1_value
    dec_rs2_data := io.rs2_value
  }

  io.out.ex.dec_rs1_data := dec_rs1_data
  io.out.ex.dec_rs2_data := dec_rs2_data


  io.out.ex.exe_reg_rd_addr := dec_reg_inst(11, 7)

  // Generate immediate values.
  private val dec_imm_i = Cat(Fill(21, dec_reg_inst(31)), dec_reg_inst(30, 20))
  private val dec_imm_s = Cat(Fill(21, dec_reg_inst(31)), dec_reg_inst(30, 25), dec_reg_inst(11, 7))
  private val dec_imm_b = Cat(Fill(20, dec_reg_inst(31)), dec_reg_inst(7), dec_reg_inst(30, 25), dec_reg_inst(11, 8), 0.U(1.W))
  private val dec_imm_u = Cat(dec_reg_inst(31, 12), 0.U(12.W))
  private val dec_imm_j = Cat(Fill(12, dec_reg_inst(31)), dec_reg_inst(19, 12), dec_reg_inst(20), dec_reg_inst(30, 21), 0.U(1.W))

  // For CSR
  private val dec_imm_z = Cat(0.U(27.W), dec_reg_inst(19, 15))

  // generating the immediate value
  private val dec_imm = MuxLookup(io.control_in.dec_imm_sel, dec_imm_i)(Seq(
    IMM_S -> dec_imm_s,
    IMM_B -> dec_imm_b,
    IMM_U -> dec_imm_u,
    IMM_J -> dec_imm_j,
    IMM_I -> dec_imm_i,
    IMM_Z -> dec_imm_z
  ))
  // Set operands for ALU.
  io.out.ex.dec_op1 := MuxLookup(io.control_in.dec_op1_sel, 0.U(32.W))(Seq(
    OP1_RS1 -> dec_rs1_data,
    OP1_PC -> dec_reg_pc
  )) // default: OP1_0
  io.out.ex.dec_op2 := MuxLookup(io.control_in.dec_op2_sel, 0.U(32.W))(Seq(
    OP2_RS2 -> dec_rs2_data,
    OP2_IMM -> dec_imm
  )) // default: OP2_0

  // CSR data and address
  io.out.ex.dec_csr_data := Mux(io.control_in.dec_op2_sel === OP2_IMM, dec_imm, dec_rs1_data)
  io.out.ex.dec_csr_addr := dec_reg_inst(31, 20)

  // Forward PC -> EXE
  io.out.ex.exe_reg_pc := dec_reg_pc
  io.out.ex.exe_reg_pc4 := dec_reg_pc4
  io.out.ex.dec_inst := dec_reg_inst
  io.out.ex.dec_tid := dec_reg_tid

  // TID, INST -> Control
  io.control_out.dec_tid := dec_reg_tid
  io.control_out.dec_inst := dec_reg_inst
}

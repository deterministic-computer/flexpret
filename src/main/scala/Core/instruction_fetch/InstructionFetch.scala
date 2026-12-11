package flexpret.core.instruction_fetch

import Core.FlexpretConstants.{ADDR_ISPM_VAL, ADDR_ISPM_BITS, ADDR_PC_INIT, NPC_BRJMP, NPC_CSR, NPC_PLUS4, REG_ADDR_BITS}
import Core.{CSRs, Causes}
import chisel3._
import chisel3.util._
import flexpret.core.FlexpretConfiguration

class InstructionFetch(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new IFStageIO())

  // The state of this pipeline stage.
  val if_reg_tid = Reg(UInt(conf.threadBits.W))
  val if_reg_pc  = if (conf.threads > 1) Reg(UInt(32.W)) else Wire(UInt(32.W))
  val if_reg_pcs = RegInit(VecInit(Seq.fill(conf.threads)(ADDR_PC_INIT)))
  val if_pc_plus4 = Wire(UInt(32.W))

  // Compute PC+4 of fetched thread.
  if_pc_plus4 := if_reg_pc + 4.U

  // Next PC generation: for each thread, determine the next value of its PC register.
  val next_pcs = Wire(Vec(conf.threads, UInt(32.W)))
  for (tid <- 0 until conf.threads) {
    next_pcs(tid) := if_reg_pcs(tid)
  } // default: hold

  // If the signal per thread is simple increment
  when(io.ctrl_in.next_pc_sel(if_reg_tid) === NPC_PLUS4) {
    next_pcs(if_reg_tid) := if_pc_plus4
  }

  // If the signal per Thread is a brand / jump
  for (tid <- 0 until conf.threads) {
    when(io.ctrl_in.next_pc_sel(tid) === NPC_BRJMP) {
      next_pcs(tid) := io.npc_brjmp_target
    }
  }

  // higher priority than BRJMP
  if (conf.exceptions) {
    for (tid <- 0 until conf.threads) {
      when(io.ctrl_in.next_pc_sel(tid) === NPC_CSR) {
        when(io.ctrl_in.next_pc_sel_csr_addr === CSRs.evec.U) {
          next_pcs(tid) := io.npc_evec_target
        }
      }
    }
  }

  // When the signal per thread comes from a CSR access
  for (tid <- 0 until conf.threads) {
    when(io.ctrl_in.next_pc_sel(tid) === NPC_CSR) {
      when(io.ctrl_in.next_pc_sel_csr_addr === CSRs.mepc.U) {
        next_pcs(tid) := io.npc_mepc_target
      }
    }
  }

  // Provide next PC address (PC of scheduled thread) to instruction memory.
  val next_pc = next_pcs(io.ctrl_in.next_tid)
  io.imem_r_addr := next_pc(31, 2)
  io.imem_r_enable := (if (conf.iMemForceEn) true.B else io.ctrl_in.next_valid)

  // Update fetch stage registers.
  if_reg_tid := io.ctrl_in.next_tid
  if_reg_pc := (if (conf.threads > 1) next_pc else if_reg_pcs(0))
  if_reg_pcs := next_pcs

  // Instruction is returned by instruction memory (1-cycle latency).
  val if_inst = io.imem_r_data_out

  // Provide rs1 and rs2 addresses to register file read ports.
  io.regfile_rd(0).thread := if_reg_tid
  io.regfile_rd(0).addr   := if_inst(19, 15)
  io.regfile_rd(1).thread := if_reg_tid
  io.regfile_rd(1).addr   := if_inst(24, 20)

  // Provide data to control.
  io.if_out.if_tid := if_reg_tid

  // Exception checks.
  if (conf.causes.contains(Causes.misaligned_fetch)) {
    io.if_out.if_exc_misaligned := if_reg_pc(1, 0) =/= 0.U
  } else {
    io.if_out.if_exc_misaligned := false.B
  }
  if (conf.causes.contains(Causes.fault_fetch)) {
    io.if_out.if_exc_fault := if_reg_pc(31, conf.iMemAddrBits + 2) =/=
      Cat(ADDR_ISPM_VAL, 0.U((30 - ADDR_ISPM_BITS - conf.iMemAddrBits).W))
  } else {
    io.if_out.if_exc_fault := false.B
  }

  // Pipeline output to decode stage.
  io.out.fetch.tid  := if_reg_tid
  io.out.fetch.pc   := if_reg_pc
  io.out.fetch.pc4  := if_pc_plus4
  io.out.fetch.inst := if_inst
}

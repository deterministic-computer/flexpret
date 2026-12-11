/******************************************************************************
 * File: Datapath.scala
 * Description: Datapath
 * Author: Michael Zimmer (mzimmer@eecs.berkeley.edu)
 * Author: Edward Wang (edwardw@eecs.berkeley.edu)
 * License: See LICENSE.txt
 * ******************************************************************************/
package flexpret.core

import chisel3._
import chisel3.util._
import Core.Causes
import Core.FlexpretConstants._
import Core.LoadStore
import Core.CSRs
import flexpret.core.instruction_decode.{InstructionDecode}
import flexpret.core.instruction_fetch.InstructionFetch
import flexpret.core.execute.{ExecuteStage, ExecuteStageIO}

class Datapath(confHash: UInt, val debug: Boolean = false)(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new Bundle {
    val control = Flipped(new ControlDatapathIO())
    val imem = Flipped(new InstMemCoreIO())
    val dmem = Flipped(new DataMemCoreIO())
    val bus = Flipped(new BusIO())
    val host = new HostIO()
    val gpio = new GPIO()
    val int_exts = Input(Vec(conf.threads, Bool()))
    val imem_store = Output(Bool())

    // Debugging-only inputs.
    val debugIO = if (!debug) None else Some(new Bundle {
      // Mock register file I/Os for rs1.
      val rs1_thread = Output(UInt(conf.threadBits.W))
      val rs1_addr = Output(UInt(REG_ADDR_BITS.W))
      val rs1_value = Input(UInt(32.W))
      // Mock register file I/Os for rs2.
      val rs2_thread = Output(UInt(conf.threadBits.W))
      val rs2_addr = Output(UInt(REG_ADDR_BITS.W))
      val rs2_value = Input(UInt(32.W))
      // Other pipeline signals.
      val exe_alu_result = Output(UInt(32.W))

    })
  })

  // ************************************************************
  // Pipeline Registers and Cross-Stage Signals


  // memory stage
  val mem_reg_tid = Reg(UInt())
  val mem_reg_rd_addr = Reg(UInt())
  val mem_reg_rd_data = Reg(UInt()) // result from execute stage
  val mem_reg_address = Reg(UInt())
  val mem_evec = Wire(UInt())
  val mem_mepc  = Wire(UInt())

  val mem_rd_data = Wire(UInt())

  // writeback stage
  val wb_reg_tid = Reg(UInt())
  val wb_reg_rd_addr = Reg(UInt())
  val wb_reg_rd_data = Reg(UInt())

  val wb_rd_data = Wire(UInt())

  // ************************************************************
  // Instruction Fetch

  val regfile = Module(RegisterFile(readPorts = 2, writePorts = 1))
  val if_stage = Module(new InstructionFetch())

  // Execute stage module
  val execute = Module(new ExecuteStage(confHash))
  // Provide IF thread ID to Execute stage for CSR timing logic
  execute.io.if_tid := if_stage.io.if_tid

  // Control -> IF
  if_stage.io.next_pc_select := io.control.next_pc_sel
  if_stage.io.next_pc_sel_csr_addr := io.control.next_pc_sel_csr_addr
  if_stage.io.next_tid := io.control.next_tid
  if_stage.io.next_valid := io.control.next_valid

  // I-Mem <-> IF
  io.imem.r.addr := if_stage.io.imem_r_addr
  io.imem.r.enable := if_stage.io.imem_r_enable
  if_stage.io.imem_r_data_out := io.imem.r.data_out

  // Forward signals (EXE/MEM -> IF)
  if_stage.io.npc_brjmp_target := (if (conf.regBrJmp) mem_reg_address else execute.io.ctrl_out.exe_address)
  if_stage.io.npc_evec_target  := (if (conf.regEvec) mem_evec else execute.io.ctrl_out.exe_evec)
  if_stage.io.npc_mepc_target  := execute.io.ctrl_out.exe_mepc

  // IF -> Register File
  regfile.io.read(0).thread := if_stage.io.regfile_rd(0).thread
  regfile.io.read(0).addr   := if_stage.io.regfile_rd(0).addr
  regfile.io.read(1).thread := if_stage.io.regfile_rd(1).thread
  regfile.io.read(1).addr   := if_stage.io.regfile_rd(1).addr
  if (debug) io.debugIO.get.rs1_thread := if_stage.io.regfile_rd(0).thread
  if (debug) io.debugIO.get.rs1_addr   := if_stage.io.regfile_rd(0).addr
  if (debug) io.debugIO.get.rs2_thread := if_stage.io.regfile_rd(1).thread
  if (debug) io.debugIO.get.rs2_addr   := if_stage.io.regfile_rd(1).addr

  // IF -> Control
  io.control.if_tid := if_stage.io.if_tid
  io.control.if_exc_misaligned := if_stage.io.if_exc_misaligned
  io.control.if_exc_fault := if_stage.io.if_exc_fault

  // ************************************************************
  // Decode Stage

  // rs1 and rs2 are returned by register file, but updated value may need to be
  // forwarded from later stages.
  val regfile_rs1_data = if (debug) io.debugIO.get.rs1_value else regfile.io.read(0).data
  val regfile_rs2_data = if (debug) io.debugIO.get.rs2_value else regfile.io.read(1).data

  val instruction_decode = Module(new InstructionDecode())

  // IF -> ID
  instruction_decode.io.in := if_stage.io.out.fetch

  // EXE -> ID
  instruction_decode.io.exe_in.exe_rd_data := execute.io.out.mem.mem_reg_rd_data
  instruction_decode.io.exe_in.mem_rd_data := mem_rd_data
  instruction_decode.io.exe_in.wb_rd_data := wb_rd_data

  // Register File -> ID
  instruction_decode.io.rs1_value := regfile_rs1_data
  instruction_decode.io.rs2_value := regfile_rs2_data

  // Control -> ID
  instruction_decode.io.control_in := io.control.id_out

  // ID -> Control
  io.control.dec_tid := instruction_decode.io.control_out.dec_tid
  io.control.dec_inst := instruction_decode.io.control_out.dec_inst

  // Connect Execute stage inputs and control signals
  execute.io.in.ex := instruction_decode.io.out.ex
  // Control signals
  execute.io.ctrl_in.exe_alu_type := io.control.exe_alu_type
  execute.io.ctrl_in.exe_br_type := io.control.exe_br_type
  execute.io.ctrl_in.exe_csr_type := io.control.exe_csr_type
  execute.io.ctrl_in.exe_mul_type := io.control.exe_mul_type
  execute.io.ctrl_in.exe_rd_data_sel := io.control.exe_rd_data_sel
  execute.io.ctrl_in.exe_mem_type := io.control.exe_mem_type
  execute.io.ctrl_in.exe_load := io.control.exe_load
  execute.io.ctrl_in.exe_store := io.control.exe_store
  execute.io.ctrl_in.exe_csr_write := io.control.exe_csr_write
  execute.io.ctrl_in.exe_exception := io.control.exe_exception
  execute.io.ctrl_in.exe_cause := io.control.exe_cause
  execute.io.ctrl_in.exe_kill := io.control.exe_kill
  execute.io.ctrl_in.exe_sleep_du := io.control.exe_sleep_du
  execute.io.ctrl_in.exe_sleep_wu := io.control.exe_sleep_wu
  execute.io.ctrl_in.exe_ie := io.control.exe_ie
  execute.io.ctrl_in.exe_ee := io.control.exe_ee
  execute.io.ctrl_in.exe_mret := io.control.exe_mret
  execute.io.ctrl_in.exe_cycle := io.control.exe_cycle
  execute.io.ctrl_in.exe_instret := io.control.exe_instret
  execute.io.ctrl_in.exe_valid := io.control.exe_valid
  execute.io.ctrl_in.timer_expire_du_wu := io.control.timer_expire_du_wu

  // Connect memory and bus interfaces
  execute.io.dmem <> io.dmem
  execute.io.imem.rw <> io.imem.rw
  execute.io.imem.r.data_out := 0.U
  execute.io.bus <> io.bus
  execute.io.int_exts := io.int_exts
  // CSR read data not used directly
  execute.io.csr_rdata := 0.U
  io.imem_store := execute.io.out.mem.imem_store
    if (debug) io.debugIO.get.exe_alu_result := execute.io.debug_alu_result
  // Provide data to control.


  // Connect control signals from Execute stage
  io.control.exe_br_cond := execute.io.ctrl_out.exe_br_cond
  io.control.exe_tid := execute.io.ctrl_out.exe_tid
  io.control.exe_rd_addr := execute.io.ctrl_out.exe_rd_addr
   io.control.exe_expire_du := execute.io.ctrl_out.exe_expire_du
   io.control.exe_expire_wu := execute.io.ctrl_out.exe_expire_wu
   io.control.exe_expire_ie := execute.io.ctrl_out.exe_expire_ie
   io.control.exe_expire_ee := execute.io.ctrl_out.exe_expire_ee
   io.control.timer_expire_du_wu := execute.io.ctrl_out.timer_expire_du_wu

  // Exceptions from execute stage to control
  io.control.exe_int_ext := execute.io.ctrl_out.exe_int_ext
  io.control.exe_exc_priv_inst := execute.io.ctrl_out.exe_exc_priv_inst
  io.control.exe_exc_load_misaligned := execute.io.ctrl_out.exe_exc_load_misaligned
  io.control.exe_exc_load_fault := execute.io.ctrl_out.exe_exc_load_fault
  io.control.exe_exc_store_misaligned := execute.io.ctrl_out.exe_exc_store_misaligned
  io.control.exe_exc_store_fault := execute.io.ctrl_out.exe_exc_store_fault

  // Provide inputs to memory stage registers from Execute outputs
  mem_reg_tid := execute.io.out.mem.mem_reg_tid
  mem_reg_rd_addr := execute.io.out.mem.mem_reg_rd_addr
  mem_reg_rd_data := execute.io.out.mem.mem_reg_rd_data
  mem_reg_address := execute.io.out.mem.mem_reg_address

  // ************************************************************
  // Memory Stage

  // Data to store back to rd can come from execute stage or data memory.
  mem_rd_data :=
    Mux(io.control.mem_rd_data_sel === MEM_RD_MEM, execute.io.out.mem.load_data,
      Mux(io.control.mem_rd_data_sel === MEM_RD_MUL, execute.io.out.mem.mem_mul_result,
        // MEM_RD_REG
        mem_reg_rd_data)
    ) //mul

  // Provide inputs to rd port of register file.
  regfile.io.write(0).thread := mem_reg_tid
  regfile.io.write(0).addr := mem_reg_rd_addr
  regfile.io.write(0).data := mem_rd_data
  regfile.io.write(0).enable := io.control.mem_rd_write

  io.control.mem_tid := mem_reg_tid
  io.control.mem_rd_addr := mem_reg_rd_addr

  // thread scheduling
  io.control.csr_slots := execute.io.csr_out.slots
  io.control.csr_tmodes := execute.io.csr_out.tmodes

  // I/O
  for (tid <- 0 until conf.threads) {
    io.host.to_host(tid) := execute.io.csr_out.host.to_host(tid)
  }
  io.gpio <> execute.io.csr_out.gpio


  // trap handling address, depends on conf.regEvec
  mem_evec := execute.io.csr_out.evecs(mem_reg_tid)
  mem_mepc := execute.io.csr_out.mepcs(mem_reg_tid)

  wb_reg_tid := mem_reg_tid
  wb_reg_rd_addr := mem_reg_rd_addr
  wb_reg_rd_data := mem_rd_data

  // ************************************************************
  // Writeback Stage
  wb_rd_data := wb_reg_rd_data

  io.control.wb_tid := wb_reg_tid
  io.control.wb_rd_addr := wb_reg_rd_addr

}

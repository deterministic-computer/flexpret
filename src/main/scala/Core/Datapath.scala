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
import _root_.Core.FlexpretConstants._
import flexpret.core.instruction_decode.InstructionDecode
import flexpret.core.instruction_fetch.InstructionFetch
import flexpret.core.execute.ExecuteStage
import flexpret.core.memory.MemoryStage
import flexpret.core.writeback.WritebackStage
import flexpret.core.noc.{PortalConfig, PortalConfigCmd, NocWriteRequest, NocTxIntent}

class Datapath(
    confHash: UInt,
    val debug: Boolean = false,
    val gridWidth: Int = 2,
    val gridHeight: Int = 2
)(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new Bundle {
    val control = Flipped(new ControlDatapathIO())
    val imem = Flipped(new InstMemCoreIO())
    val dmem = Flipped(new DataMemCoreIO())
    val bus = Flipped(new BusIO())
    val host = new HostIO()
    val gpio = new GPIO()
    val int_exts = Input(Vec(conf.threads, Bool()))
    val imem_store = Output(Bool())
    val nocPortalCfg = Decoupled(new PortalConfigCmd(
      PortalConfig.PortalIdWidth,
      PortalConfig.AddrWidth,
      PortalConfig.SizeBitsWidth,
      PortalConfig.DirectionWidth
    ))
    val nocRallypointCfg = Decoupled(new RallypointConfigCmd(
      PortalConfig.RallypointIdWidth,
      32
    ))
    val nocAwait = Output(new RallypointAwaitRequest(
      conf.threadBits,
      PortalConfig.RallypointIdWidth
    ))
    val nocSignal = Decoupled(new NocTxIntent(conf.threadBits))
    val nocWrite = Decoupled(new NocWriteRequest(conf.threadBits, 32, 32))
    val threadBlocked = Input(Vec(conf.threads, Bool()))
    val awaitBlock = Input(Bool())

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
  // Stage modules
  // ************************************************************

  val regfile = Module(RegisterFile(readPorts = 2, writePorts = 1))
  val if_stage = Module(new InstructionFetch())
  val instruction_decode = Module(new InstructionDecode())
  val execute = Module(new ExecuteStage(confHash, gridWidth, gridHeight))
  val memory = Module(new MemoryStage())
  val writeback = Module(new WritebackStage())

  // ************************************************************
  // Instruction Fetch
  // ************************************************************

  // Control -> IF
  if_stage.io.ctrl_in <> io.control.if_ctrl

  // IF -> Control
  io.control.if_in <> if_stage.io.if_out

  // Provide IF thread ID to Execute stage for CSR timing logic
  execute.io.if_tid := if_stage.io.if_out.if_tid

  // I-Mem <-> IF
  io.imem.r.addr := if_stage.io.imem_r_addr
  io.imem.r.enable := if_stage.io.imem_r_enable
  if_stage.io.imem_r_data_out := io.imem.r.data_out

  // Forward signals (EXE/MEM -> IF)
  if_stage.io.npc_brjmp_target :=
    (if (conf.regBrJmp) memory.io.out.if_stage.mem_reg_address
     else execute.io.ctrl_out.if_stage.exe_address)
  if_stage.io.npc_evec_target :=
    (if (conf.regEvec) memory.io.out.if_stage.mem_evec
     else execute.io.ctrl_out.if_stage.exe_evec)
  if_stage.io.npc_mepc_target := execute.io.ctrl_out.if_stage.exe_mepc

  // IF -> Register File
  regfile.io.read(0).thread := if_stage.io.regfile_rd(0).thread
  regfile.io.read(0).addr   := if_stage.io.regfile_rd(0).addr
  regfile.io.read(1).thread := if_stage.io.regfile_rd(1).thread
  regfile.io.read(1).addr   := if_stage.io.regfile_rd(1).addr

  if (debug) {
    io.debugIO.get.rs1_thread := if_stage.io.regfile_rd(0).thread
    io.debugIO.get.rs1_addr   := if_stage.io.regfile_rd(0).addr
    io.debugIO.get.rs2_thread := if_stage.io.regfile_rd(1).thread
    io.debugIO.get.rs2_addr   := if_stage.io.regfile_rd(1).addr
  }

  // ************************************************************
  // Decode Stage
  // ************************************************************

  // rs1 and rs2 are returned by register file, but updated value may need to be
  // forwarded from later stages.
  private val regfile_rs1_data = if (debug) io.debugIO.get.rs1_value else regfile.io.read(0).data
  private val regfile_rs2_data = if (debug) io.debugIO.get.rs2_value else regfile.io.read(1).data

  // IF -> ID
  instruction_decode.io.in := if_stage.io.out.fetch

  // Control -> ID
  instruction_decode.io.control_in <> io.control.id_ctrl

  // ID -> Control
  io.control.id_in <> instruction_decode.io.control_out

  // EXE/MEM/WB -> ID forwarding
  instruction_decode.io.exe_in.exe_rd_data := execute.io.out.mem.mem_reg_rd_data
  instruction_decode.io.exe_in.mem_rd_data := memory.io.out.mem.mem_rd_data
  instruction_decode.io.exe_in.wb_rd_data  := writeback.io.out.wb_rd_data

  // Register File -> ID
  instruction_decode.io.rs1_value := regfile_rs1_data
  instruction_decode.io.rs2_value := regfile_rs2_data

  // ************************************************************
  // Execute Stage
  // ************************************************************

  // ID -> EXE
  execute.io.in.ex := instruction_decode.io.out.ex

  // Control -> EXE
  execute.io.ctrl_in <> io.control.exe_ctrl

  // EXE -> Control
  io.control.exe_in <> execute.io.ctrl_out.ctrl

  // Connect memory and bus interfaces
  execute.io.dmem <> io.dmem
  execute.io.imem.rw <> io.imem.rw
  execute.io.imem.r.data_out := 0.U
  execute.io.bus <> io.bus
  execute.io.int_exts := io.int_exts
  io.imem_store := execute.io.imem_store

  if (debug) io.debugIO.get.exe_alu_result := execute.io.debug_alu_result

  // ************************************************************
  // Memory Stage
  // ************************************************************

  // EXE -> MEM
  memory.io.in.mem <> execute.io.out.mem
  memory.io.csr_in.evecs := execute.io.csr_out.evecs

  // Control -> MEM
  memory.io.ctrl_in <> io.control.mem_ctrl

  // MEM -> Control
  io.control.mem_in.mem_tid     := memory.io.out.mem.mem_tid
  io.control.mem_in.mem_rd_addr := memory.io.out.mem.mem_rd_addr

  // Register-file write port
  regfile.io.write(0) <> memory.io.regfile_write

  // CSR scheduling information is produced by the Execute stage.
  io.control.csr_in <> execute.io.csr_out.schedule

  // Host and GPIO pass-through
  io.host <> execute.io.csr_out.host
  io.gpio <> execute.io.csr_out.gpio
  io.nocPortalCfg.valid := execute.io.csr_out.nocPortalCfg.valid
  io.nocPortalCfg.bits  := execute.io.csr_out.nocPortalCfg.bits
  execute.io.csr_out.nocPortalCfg.ready := io.nocPortalCfg.ready

  io.nocRallypointCfg.valid := execute.io.csr_out.nocRallypointCfg.valid
  io.nocRallypointCfg.bits  := execute.io.csr_out.nocRallypointCfg.bits
  execute.io.csr_out.nocRallypointCfg.ready := io.nocRallypointCfg.ready

  io.nocAwait := execute.io.csr_out.nocAwait

  io.nocSignal.valid := execute.io.csr_out.nocSignal.valid
  io.nocSignal.bits  := execute.io.csr_out.nocSignal.bits
  execute.io.csr_out.nocSignal.ready := io.nocSignal.ready

  io.nocWrite.valid := execute.io.nocWrite.valid
  io.nocWrite.bits  := execute.io.nocWrite.bits
  execute.io.nocWrite.ready := io.nocWrite.ready

  io.control.threadBlocked := io.threadBlocked
  io.control.awaitBlock := io.awaitBlock

  // ************************************************************
  // Writeback Stage
  // ************************************************************

  // MEM -> WB
  writeback.io.in.mem <> memory.io.out.mem

  // WB -> Control
  io.control.wb_in.wb_tid     := writeback.io.out.wb_tid
  io.control.wb_in.wb_rd_addr := writeback.io.out.wb_rd_addr
}

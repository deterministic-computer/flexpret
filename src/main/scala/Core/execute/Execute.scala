package flexpret.core.execute

import Core.FlexpretConstants.{BR_EQ, BR_GE, BR_GEU, BR_LT, BR_LTU, BR_NE, EXE_RD_CSR, EXE_RD_PC4}

import Core.{CSRs, LoadStore}
import chisel3.util.MuxLookup
import chisel3._
import flexpret.core.{ALU, CSR, FlexpretConfiguration, Multiplier}
import flexpret.core.noc.PortalConfig

class ExecuteStage(
    confHash: UInt,
    val gridWidth: Int = 2,
    val gridHeight: Int = 2
)(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new ExecuteStageIO())

  val alu = Module(new ALU)
  val loadstore = Module(new LoadStore())
  val csr = Module(new CSR(confHash, conf, gridWidth, gridHeight))

  // execute stage input registers
  val exe_reg_inst = RegNext(io.in.ex.dec_inst)
  val exe_reg_tid = RegNext(io.in.ex.dec_tid)
  val exe_reg_rd_addr = RegNext(io.in.ex.exe_reg_rd_addr)
  val exe_reg_op1 = RegNext(io.in.ex.dec_op1) // either rs1, PC, or 0
  val exe_reg_op2 = RegNext(io.in.ex.dec_op2) // either rs2, immediate, 0, or 4
  val exe_reg_rs1_data = RegNext(io.in.ex.dec_rs1_data) // branch check
  val exe_reg_rs2_data = RegNext(io.in.ex.dec_rs2_data) // branch check, store data
  val exe_reg_pc = RegNext(io.in.ex.exe_reg_pc) // exception address
  val exe_reg_pc4 = RegNext(io.in.ex.exe_reg_pc4) // rd for JAL*
  val exe_reg_csr_addr = RegNext(io.in.ex.dec_csr_addr)
  val exe_reg_csr_data = RegNext(io.in.ex.dec_csr_data)

  val exe_alu_result = Wire(UInt(32.W))
  io.debug_alu_result := exe_alu_result
  val exe_address = Wire(UInt())
  val exe_rd_data = Wire(UInt())
  val exe_evec = Wire(UInt()) // trap handler address

  // return of trap address for the three differnet priviledge modes
  val exe_mepc  = Wire(UInt())

  // ALU
  alu.io.op1 := exe_reg_op1
  alu.io.op2 := exe_reg_op2
  alu.io.shift := exe_reg_op2(4, 0)
  alu.io.func := io.ctrl_in.exe_alu_type
  exe_alu_result := alu.io.result
  // ALU is used to calculate address for L*, S*, J*, B*
  exe_address := exe_alu_result

  // Check branch condition.
  val exe_br_cond = Wire(Bool())
  val exe_lt = exe_reg_rs1_data.asSInt < exe_reg_rs2_data.asSInt
  val exe_ltu = exe_reg_rs1_data < exe_reg_rs2_data
  val exe_eq = exe_reg_rs1_data === exe_reg_rs2_data
  val def_exe_br_cond = false.B
  exe_br_cond := MuxLookup(io.ctrl_in.exe_br_type, def_exe_br_cond)(Seq(
    BR_EQ -> exe_eq,
    BR_LT -> exe_lt,
    BR_LTU -> exe_ltu,
    BR_NE -> !exe_eq,
    BR_GE -> !exe_lt,
    BR_GEU -> !exe_ltu
  ))

  // Multiplier
  val mem_mul_result = WireInit(0.U(32.W))
  if (conf.mul) {
    val mult = Module(new Multiplier())
    mult.io.op1 := exe_reg_op1
    mult.io.op2 := exe_reg_op2
    mult.io.func := io.ctrl_in.exe_mul_type
    mem_mul_result := mult.io.result
  }

  // Load and Store Unit
  // Request in execute stage, response in memory stage.
  // memories and bus
  loadstore.io.dmem <> io.dmem
  loadstore.io.imem.r <> DontCare // loadstore only uses write port
  loadstore.io.imem.rw <> io.imem.rw
  loadstore.io.bus <> io.bus
  // datapath inputs
  loadstore.io.addr := exe_address
  loadstore.io.thread := exe_reg_tid
  loadstore.io.load := io.ctrl_in.exe_load
  loadstore.io.store := io.ctrl_in.exe_store
  loadstore.io.mem_type := io.ctrl_in.exe_mem_type
  loadstore.io.data_in := exe_reg_rs2_data
  // control inputs
  loadstore.io.kill := io.ctrl_in.exe_kill

  // Debug signals
  io.imem_store := loadstore.io.imem_store
   // Default assignments for unused output ports
   io.imem.r.addr := 0.U(conf.iMemAddrBits.W)
   io.imem.r.enable := false.B

  // Control and Status Register (CSR) Unit
  val exe_csr_data = if (conf.dedicatedCsrData) exe_reg_csr_data else exe_alu_result
  // CSR modification
  csr.io.rw.addr := exe_reg_csr_addr
  csr.io.rw.thread := exe_reg_tid
  csr.io.rw.csr_type := io.ctrl_in.exe_csr_type
  csr.io.rw.write := io.ctrl_in.exe_csr_write
  csr.io.rw.data_in := exe_csr_data
  csr.io.rw.valid := io.ctrl_in.exe_valid
  // Provide dummy thread IDs for CSR (not used directly here)
  csr.io.if_tid := io.if_tid
  csr.io.dec_tid := exe_reg_tid

  // exception handling
  csr.io.kill := io.ctrl_in.exe_kill
  csr.io.exception := io.ctrl_in.exe_exception
  csr.io.epc := exe_reg_pc
  csr.io.cause := io.ctrl_in.exe_cause

  // timing instructions
  csr.io.sleep_du := io.ctrl_in.exe_sleep_du
  csr.io.sleep_wu := io.ctrl_in.exe_sleep_wu

  csr.io.ie := io.ctrl_in.exe_ie
  csr.io.ee := io.ctrl_in.exe_ee
  io.ctrl_out.ctrl.exe_expire_du := csr.io.expire_du
  io.ctrl_out.ctrl.exe_expire_wu := csr.io.expire_wu
  io.ctrl_out.ctrl.exe_expire_ie := csr.io.expire_ie
  io.ctrl_out.ctrl.exe_expire_ee := csr.io.expire_ee
  io.ctrl_out.ctrl.timer_expire_du_wu := csr.io.timer_expire_du_wu



  // privileged
  csr.io.mret := io.ctrl_in.exe_mret

  // external interrupt (per thread)
  csr.io.int_exts := io.int_exts

  // stats (not designed for performance)
  csr.io.cycle := io.ctrl_in.exe_cycle
  csr.io.instret := io.ctrl_in.exe_instret

  // trap handling address, depends on conf.regEvec
  exe_evec := csr.io.evecs(exe_reg_tid)
  exe_mepc  := csr.io.mepcs(exe_reg_tid)

  // memory protection
  loadstore.io.dmem_protection := csr.io.dmem_protection
  loadstore.io.imem_protection := csr.io.imem_protection


  // Only keep needed result for rd.
  exe_rd_data := Mux(io.ctrl_in.exe_rd_data_sel === EXE_RD_CSR, csr.io.rw.data_out,
    Mux(io.ctrl_in.exe_rd_data_sel === EXE_RD_PC4, exe_reg_pc4,
      exe_alu_result)) // default: EXE_RD_ALU


  // ------------------------------------------------------------
  // Output assignments to Connect with Datapath
  // Control signals back to Control
  io.ctrl_out.ctrl.exe_br_cond := exe_br_cond
  io.ctrl_out.ctrl.exe_tid := exe_reg_tid
  io.ctrl_out.ctrl.exe_rd_addr := exe_reg_rd_addr
  io.ctrl_out.ctrl.exe_int_ext := csr.io.int_ext
  io.ctrl_out.ctrl.exe_exc_priv_inst := csr.io.priv_fault
  io.ctrl_out.ctrl.exe_exc_load_misaligned := loadstore.io.load_misaligned
  io.ctrl_out.ctrl.exe_exc_load_fault := loadstore.io.load_fault
  io.ctrl_out.ctrl.exe_exc_store_misaligned := loadstore.io.store_misaligned
  io.ctrl_out.ctrl.exe_exc_store_fault := loadstore.io.store_fault
  // Blocking await needs PC+4 as its continuation target through the branch path.
  val isAwaitCsrWrite =
    io.ctrl_in.exe_csr_write && (exe_reg_csr_addr === CSRs.noc_await_addr.U)
  val exe_branch_target = Mux(isAwaitCsrWrite, exe_reg_pc4, exe_address)

  io.ctrl_out.if_stage.exe_address := exe_branch_target
  io.ctrl_out.if_stage.exe_evec := exe_evec
  io.ctrl_out.if_stage.exe_mepc := exe_mepc

  // Outputs to memory stage
  io.out.mem.mem_reg_tid := exe_reg_tid
  io.out.mem.mem_reg_rd_addr := exe_reg_rd_addr
  io.out.mem.mem_reg_rd_data := exe_rd_data
  io.out.mem.mem_reg_address := exe_branch_target
  io.out.mem.load_data := loadstore.io.data_out
  io.out.mem.mem_mul_result := mem_mul_result

  // CSR outputs for host, gpio, slots, etc.
  io.csr_out.schedule.slots := csr.io.slots
  io.csr_out.schedule.tmodes := csr.io.tmodes
  io.csr_out.evecs := csr.io.evecs
  io.csr_out.host <> csr.io.host
  io.csr_out.gpio <> csr.io.gpio

  io.csr_out.nocPortalCfg.valid := csr.io.noc_portal_cfg.valid
  io.csr_out.nocPortalCfg.bits  := csr.io.noc_portal_cfg.bits
  csr.io.noc_portal_cfg.ready   := io.csr_out.nocPortalCfg.ready

  io.csr_out.nocRallypointCfg.valid := csr.io.noc_rallypoint_cfg.valid
  io.csr_out.nocRallypointCfg.bits  := csr.io.noc_rallypoint_cfg.bits
  csr.io.noc_rallypoint_cfg.ready   := io.csr_out.nocRallypointCfg.ready

  io.csr_out.nocAwait := csr.io.noc_await

  io.csr_out.nocSignal.valid := csr.io.noc_signal.valid
  io.csr_out.nocSignal.bits  := csr.io.noc_signal.bits
  csr.io.noc_signal.ready    := io.csr_out.nocSignal.ready

  // Forward committed stores in the reserved send-portal window to the NoC controller.
  val sendWindowStart = PortalConfig.SendPortalBaseAddr.U(32.W)
  val sendWindowEnd   = PortalConfig.SendPortalEndAddr.U(32.W)
  val inSendPortalWindow =
    (exe_address >= sendWindowStart) && (exe_address < sendWindowEnd)

  io.nocWrite.valid :=
    io.ctrl_in.exe_valid &&
    io.ctrl_in.exe_store &&
    !io.ctrl_in.exe_kill &&
    inSendPortalWindow
  io.nocWrite.bits.threadId := exe_reg_tid
  io.nocWrite.bits.addr     := exe_address
  io.nocWrite.bits.data     := exe_reg_rs2_data

}
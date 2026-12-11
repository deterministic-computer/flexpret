package flexpret.core.instruction_fetch

import Core.FlexpretConstants.{NPC_WI, REG_ADDR_BITS}
import chisel3.{Bool, Bundle, Input, Output, UInt, Vec, fromIntToWidth}
import flexpret.core.FlexpretConfiguration

class IFStageIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // === From Scheduler / Controller ===
  val ctrl_in = new Bundle {
    // This is all the inputs for updating the different pc for the different hw threads
    val next_pc_sel          = Input(Vec(conf.threads, UInt(NPC_WI.W)))
    // This is relevant for checking for any traps and then jumping into pre-defines OS sections
    val next_pc_sel_csr_addr = Input(UInt(12.W))
    // This tells the IF, which thread to advance next (thread-id)
    val next_tid             = Input(UInt(conf.threadBits.W))
    // Tells if the IF stage should be enabled
    val next_valid           = Input(Bool())
  }

  // === From Instruction Memory (1-cycle read) ===
  // The PC is written to this address and the SRAM will provide the instruction at that location
  // one cycle delayed at imem_r_data_out
  val imem_r_data_out      = Input(UInt(32.W))
  val imem_r_addr          = Output(UInt(conf.iMemAddrBits.W))
  val imem_r_enable        = Output(Bool())

  // === Forward signals from later stages (branch/jump/CSR redirects) ===
  // If the next PC source is NPC_BRJMP or NPC_CSR, the PC comes from a later
  // stage through one of these inputs
  val npc_brjmp_target     = Input(UInt(32.W))  // from EXE or MEM (cfg-dependent)
  val npc_evec_target      = Input(UInt(32.W))  // from EXE or MEM (cfg-dependent)
  val npc_mepc_target      = Input(UInt(32.W))  // from EXE

  // === To Register File (read port addresses) ===
  // This is important to get this into the register files, so later it can be used in calculations
  // like calculating relative jumps
  val regfile_rd = Vec(2, new Bundle {
    val thread = Output(UInt(conf.threadBits.W))
    val addr   = Output(UInt(REG_ADDR_BITS.W))
  })

  // === To Control (status/exceptions) ===
  val if_out = new Bundle {
    val if_tid            = Output(UInt(conf.threadBits.W))
    val if_exc_misaligned = Output(Bool())
    val if_exc_fault      = Output(Bool())
  }
  
  // === Pipeline output → DECODE stage — grouped in a sub‑bundle
  val out = new Bundle {
    // Sub‑bundle that holds the fetch‑stage payload
    class IfOutBundle extends Bundle {
      val tid  = Output(UInt(conf.threadBits.W))
      val pc   = Output(UInt(32.W))
      val pc4  = Output(UInt(32.W))
      val inst = Output(UInt(32.W))
    }
    // expose the sub‑bundle as `fetch`
    val fetch = new IfOutBundle
  }
}
package flexpret.core.memory

import chisel3._
import Core.FlexpretConstants.{MEM_RD_MEM, MEM_RD_MUL}
import flexpret.core.FlexpretConfiguration

/** Refactored memory‑stage implementation.
  *  It contains only the true MEM‑stage logic:
  *   - registers the EX/MEM payload
  *   - selects the data to write back (REG / MEM / MUL)
  *   - produces the register‑file write‑port signals
  *   - forwards the address for branch/jump and the trap vector (evec)
  */
class MemoryStage(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new MemoryStageIO())

  // ---------------------------------------------------------------------
  // EX/MEM pipeline registers (registered on the rising edge of the clock)
  // ---------------------------------------------------------------------
  val mem_reg_tid     = RegNext(io.in.mem.mem_reg_tid)
  val mem_reg_rd_addr = RegNext(io.in.mem.mem_reg_rd_addr)
  val mem_reg_rd_data = RegNext(io.in.mem.mem_reg_rd_data) // result from Execute stage
  val mem_reg_address = RegNext(io.in.mem.mem_reg_address)

  // ---------------------------------------------------------------------
  // Select the data that will be written back to the destination register.
  // ---------------------------------------------------------------------
  val mem_rd_data = Wire(UInt(32.W))
  mem_rd_data := Mux(io.ctrl_in.mem_rd_data_sel === MEM_RD_MEM, io.in.mem.load_data,
    Mux(io.ctrl_in.mem_rd_data_sel === MEM_RD_MUL, io.in.mem.mem_mul_result,
      // MEM_RD_REG (default)
      mem_reg_rd_data))

  // ---------------------------------------------------------------------
  // Register‑file write‑port (exposed for Datapath to connect to the register file)
  // ---------------------------------------------------------------------
  io.regfile_write.thread := mem_reg_tid
  io.regfile_write.addr   := mem_reg_rd_addr
  io.regfile_write.data   := mem_rd_data
  io.regfile_write.enable := io.ctrl_in.mem_rd_write

  // ---------------------------------------------------------------------
  // Outputs that flow back to Datapath / Control / IF
  // ---------------------------------------------------------------------
  io.out.mem.mem_tid     := mem_reg_tid
  io.out.mem.mem_rd_addr := mem_reg_rd_addr
  io.out.mem.mem_rd_data := mem_rd_data

  io.out.if_stage.mem_reg_address := mem_reg_address
  io.out.if_stage.mem_evec        := io.csr_in.evecs(mem_reg_tid)
}

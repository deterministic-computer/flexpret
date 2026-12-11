package flexpret.core.writeback

import chisel3._
import flexpret.core.FlexpretConfiguration

/** Writeback stage: registers the MEM-stage payload. */
class WritebackStage(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new WritebackStageIO())

  val wb_reg_tid     = RegNext(io.in.mem.mem_tid)
  val wb_reg_rd_addr = RegNext(io.in.mem.mem_rd_addr)
  val wb_reg_rd_data = RegNext(io.in.mem.mem_rd_data)

  io.out.wb_tid     := wb_reg_tid
  io.out.wb_rd_addr := wb_reg_rd_addr
  io.out.wb_rd_data := wb_reg_rd_data
}

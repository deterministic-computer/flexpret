package flexpret.core.writeback

import chisel3._
import Core.FlexpretConstants.REG_ADDR_BITS
import flexpret.core.FlexpretConfiguration

/** I/O for the writeback stage. */
class WritebackStageIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // MEM/WB payload from the memory stage
  val in = new Bundle {
    val mem = new Bundle {
      val mem_tid     = Input(UInt(conf.threadBits.W))
      val mem_rd_addr = Input(UInt(REG_ADDR_BITS.W))
      val mem_rd_data = Input(UInt(32.W))
    }
  }

  // Registered writeback payload used for forwarding / control
  val out = new Bundle {
    val wb_tid     = Output(UInt(conf.threadBits.W))
    val wb_rd_addr = Output(UInt(REG_ADDR_BITS.W))
    val wb_rd_data = Output(UInt(32.W))
  }
}

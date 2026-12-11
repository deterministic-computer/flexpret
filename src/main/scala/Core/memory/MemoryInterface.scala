package flexpret.core.memory

import chisel3._
import Core.FlexpretConstants.{MEM_RD_WI, REG_ADDR_BITS}
import flexpret.core.FlexpretConfiguration

/** I/O for the refined memory stage */
class MemoryStageIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // Inputs from Execute stage (EX/MEM payload)
  val in = new Bundle {
    val mem = new Bundle {
      val mem_reg_tid     = Input(UInt(conf.threadBits.W))
      val mem_reg_rd_addr = Input(UInt(REG_ADDR_BITS.W))
      val mem_reg_rd_data = Input(UInt(32.W))   // result from Execute stage
      val mem_reg_address = Input(UInt(32.W))   // effective address for load/store
      val load_data       = Input(UInt(32.W))   // data from LoadStore (MEM_RD_MEM)
      val mem_mul_result  = Input(UInt(32.W))   // multiplication result (MEM_RD_MUL)
    }
  }

  // Control signals consumed by the memory stage
  val ctrl_in = new Bundle {
    val mem_rd_data_sel = Input(UInt(MEM_RD_WI.W))
    val mem_rd_write    = Input(Bool())
  }

  // Minimal CSR values needed inside the MEM stage
  val csr_in = new Bundle {
    val evecs = Input(Vec(conf.threads, UInt(32.W)))
  }

  // Register‑file write‑port outputs
  val regfile_write = new Bundle {
    val thread = Output(UInt(conf.threadBits.W))
    val addr   = Output(UInt(REG_ADDR_BITS.W))
    val data   = Output(UInt(32.W))
    val enable = Output(Bool())
  }

  // Outputs that flow back to Datapath / Control / IF
  val out = new Bundle {
    val mem = new Bundle {
      val mem_tid     = Output(UInt(conf.threadBits.W))
      val mem_rd_addr = Output(UInt(REG_ADDR_BITS.W))
      val mem_rd_data = Output(UInt(32.W))
    }

    val if_stage = new Bundle {
      val mem_reg_address = Output(UInt(32.W))
      val mem_evec        = Output(UInt(32.W))
    }
  }
}

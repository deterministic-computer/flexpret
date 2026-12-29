
package flexpret.core.execute

import chisel3._
import chisel3.util._
import _root_.Core.FlexpretConstants.{REG_ADDR_BITS, CAUSE_WI, BR_WI, CSR_WI, EXE_RD_WI, MEM_WI, MUL_WI, SLOT_WI, TMODE_WI}
import flexpret.core.{FlexpretConfiguration, HostIO, GPIO, ALUTypes, DataMemCoreIO, InstMemCoreIO, BusIO, RallypointConfigCmd, RallypointAwaitRequest}
import flexpret.core.noc.{PortalConfig, PortalConfigCmd, NocWriteRequest, NocTxIntent}

/** Complete I/O for the Execute stage */
class ExecuteStageIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // Thread ID from the Instruction Fetch stage (used by CSR for timer wake logic)
  val if_tid = Input(UInt(conf.threadBits.W))
  // Output for imem store signal, used by Datapath and Top
  val imem_store = Output(Bool())
  /** Input bundle – values coming from ID (EX/EX registers) */
  class ExInBundle extends Bundle {
    val exe_reg_pc      = Input(UInt(32.W))
    val exe_reg_pc4     = Input(UInt(32.W))
    val dec_op1         = Input(UInt(32.W))
    val dec_op2         = Input(UInt(32.W))
    val exe_reg_rd_addr = Input(UInt(REG_ADDR_BITS.W))
    val dec_csr_addr    = Input(UInt(12.W))
    val dec_csr_data    = Input(UInt(32.W))
    val dec_rs1_data    = Input(UInt(32.W))
    val dec_rs2_data    = Input(UInt(32.W))
    val dec_inst        = Input(UInt(32.W))
    val dec_tid         = Input(UInt(conf.threadBits.W))
  }
  val in = new Bundle {
    val ex = Input(new ExInBundle)
  }

  /** Control signals consumed by Execute (subset of ControlDatapathIO) */
  class ExecCtrlInBundle extends Bundle {
    val exe_alu_type    = Input(ALUTypes())
    val exe_br_type     = Input(UInt(BR_WI.W))
    val exe_csr_type    = Input(UInt(CSR_WI.W))
    val exe_mul_type    = Input(UInt(MUL_WI.W))
    val exe_rd_data_sel = Input(UInt(EXE_RD_WI.W))
    val exe_mem_type    = Input(UInt(MEM_WI.W))
    // control‑flow / exception flags
    val exe_load        = Input(Bool())
    val exe_store       = Input(Bool())
    val exe_csr_write   = Input(Bool())
    val exe_exception   = Input(Bool())
    val exe_cause       = Input(UInt(CAUSE_WI.W))
    val exe_kill        = Input(Bool())
    val exe_sleep_du    = Input(Bool())
    val exe_sleep_wu    = Input(Bool())
    val exe_ie          = Input(Bool())
    val exe_ee          = Input(Bool())
    val exe_mret        = Input(Bool())
    val exe_cycle       = Input(Bool())
    val exe_instret     = Input(Bool())
    val exe_valid       = Input(Bool())
  }
  val ctrl_in = new ExecCtrlInBundle

  /** CSR output interface (outputs to Datapath and external I/O) */
  class CsrOutBundle extends Bundle {
    val schedule = new Bundle {
      val slots  = Output(Vec(8, UInt(SLOT_WI.W)))
      val tmodes = Output(Vec(conf.threads, UInt(TMODE_WI.W)))
    }
    val evecs = Output(Vec(conf.threads, UInt(32.W)))
    val host  = new HostIO()
    val gpio  = new GPIO()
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
  }
  val csr_out = new CsrOutBundle

  /** Memory interfaces (passed through to LoadStore) */
  val dmem = Flipped(new DataMemCoreIO())
  val imem = Flipped(new InstMemCoreIO())
  val bus  = Flipped(new BusIO())
  val int_exts = Input(Vec(conf.threads, Bool()))

  /** Stores in the reserved send-portal window forwarded to the NoC controller. */
  val nocWrite = Decoupled(new NocWriteRequest(conf.threadBits, 32, 32))

  /** Debug output – ALU result */
  val debug_alu_result = Output(UInt(32.W))

  /** Output bundle – values that flow to the Memory stage */
  class MemoryOutBundle extends Bundle {
    val mem_reg_tid      = Output(UInt(conf.threadBits.W))
    val mem_reg_rd_addr  = Output(UInt(REG_ADDR_BITS.W))
    val mem_reg_rd_data  = Output(UInt(32.W))   // result from Execute stage
    val mem_reg_address  = Output(UInt(32.W))   // effective address for load/store
    val load_data        = Output(UInt(32.W))   // data from LoadStore (MEM_RD_MEM)
    val mem_mul_result   = Output(UInt(32.W))   // multiplication result (MEM_RD_MUL)
  }
  val out = new Bundle {
    val mem = new MemoryOutBundle
  }

  /** Output bundle – signals that go back to Control */
  class ExecCtrlOutBundle extends Bundle {
    val ctrl = new Bundle {
      val exe_br_cond          = Output(Bool())
      val exe_tid              = Output(UInt(conf.threadBits.W))
      val exe_rd_addr          = Output(UInt(REG_ADDR_BITS.W))
      val exe_int_ext          = Output(Bool())
      val exe_exc_priv_inst    = Output(Bool())
      val exe_exc_load_misaligned = Output(Bool())
      val exe_exc_load_fault      = Output(Bool())
      val exe_exc_store_misaligned = Output(Bool())
      val exe_exc_store_fault      = Output(Bool())
      // expiration / sleep signals propagated back to Control
      val exe_expire_du          = Output(Vec(conf.threads, Bool()))
      val exe_expire_wu          = Output(Vec(conf.threads, Bool()))
      val exe_expire_ie          = Output(Vec(conf.threads, Bool()))
      val exe_expire_ee          = Output(Vec(conf.threads, Bool()))
      val timer_expire_du_wu     = Output(Vec(conf.threads, Bool()))
    }

    val if_stage = new Bundle {
      // address used by IF for branch/jump forwarding
      val exe_address = Output(UInt(32.W))
      val exe_evec    = Output(UInt(32.W))
      val exe_mepc    = Output(UInt(32.W))
    }
  }
  val ctrl_out = new ExecCtrlOutBundle
}

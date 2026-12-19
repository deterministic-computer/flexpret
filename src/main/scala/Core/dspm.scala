// Data Scratchpad Memory (DSpm) refactored to use chisel3.util.SRAM with multiple read/write ports.
// One port is dedicated to the core (CPU) and additional ports can be used by the NoC.
// The existing MMIO bus interface is retained unchanged.

package flexpret.core

import chisel3._
import chisel3.util.SRAM

/** Bundle representing a generic memory port (address, enable, data, byte mask).
  * This is used for the core port and any NoC ports.
  */
class MemoryInterface(implicit conf: FlexpretConfiguration) extends Bundle {
  // Word-aligned address (word index, not byte offset)
  val addr = Input(UInt((conf.dMemAddrBits - 2).W))
  val enable = Input(Bool())
  // Read data (32‑bit word)
  val data_out = Output(UInt(32.W))
  // Byte‑write mask – one bit per byte of the 32‑bit word
  val byte_write = Input(Vec(4, Bool()))
  // Write data (32‑bit word)
  val data_in = Input(UInt(32.W))
}

/** Original core‑side interface expected by the rest of the pipeline.
  * It matches the fields used throughout the codebase (LoadStore, Datapath, …).
  */
class DataMemCoreIO(implicit conf: FlexpretConfiguration) extends Bundle {
  val addr = Input(UInt((conf.dMemAddrBits - 2).W))
  val enable = Input(Bool())
  val data_out = Output(UInt(32.W))
  val byte_write = Input(Vec(4, Bool()))
  val data_in = Input(UInt(32.W))
}

/** DSpm with configurable number of NoC ports.
  *
  * @param numNocPorts Number of additional NoC ports (default 0).
  * @param conf        Implicit Flexpret configuration.
  */
class DSpm(numNocPorts: Int = 0)(implicit conf: FlexpretConfiguration) extends Module {
  // IO bundle: core port, optional NoC ports, and the existing bus port.
  val io = IO(new Bundle {
    val core = new DataMemCoreIO()
    val noc  = Vec(numNocPorts, new MemoryInterface())
    val bus  = new DataMemBusIO()
  })

  // Helper to split a 32‑bit word into four 8‑bit bytes (little‑endian order).
  private def split(in: UInt): Vec[UInt] = {
    VecInit(in(7, 0), in(15, 8), in(23, 16), in(31, 24))
  }

  // ---------------------------------------------------------------------
  // SRAM instance
  // ---------------------------------------------------------------------
  // The underlying memory stores a Vec of four bytes per entry so that we can
  // apply a byte‑wise write mask. We use the masked SRAM API, which creates a
  // read/write‑only interface (no pure read‑only or write‑only ports).
  private val totalReadWritePorts = 1 + numNocPorts + (if (conf.dMemBusRW) 1 else 0)
  private val sram = SRAM.masked(
    size = conf.dMemDepth,
    tpe = Vec(4, UInt(8.W)),
    numReadPorts = 0,
    numWritePorts = 0,
    numReadwritePorts = totalReadWritePorts
  )

  // ---------------------------------------------------------------------
  // Core port (index 0)
  // ---------------------------------------------------------------------
  private val corePort = sram.readwritePorts(0)
  corePort.address := io.core.addr
  corePort.enable := io.core.enable
  // Write when enable is asserted and any byte‑write mask bit is set.
  corePort.isWrite := io.core.enable && io.core.byte_write.asUInt.orR
  corePort.writeData := split(io.core.data_in)
  corePort.mask.get := io.core.byte_write
  io.core.data_out := corePort.readData.asUInt

  // ---------------------------------------------------------------------
  // NoC ports (indices 1 .. numNocPorts)
  // ---------------------------------------------------------------------
  for (i <- 0 until numNocPorts) {
    val nocIf = io.noc(i)
    val port = sram.readwritePorts(i + 1)
    port.address := nocIf.addr
    port.enable := nocIf.enable
    port.isWrite := nocIf.enable && nocIf.byte_write.asUInt.orR
    port.writeData := split(nocIf.data_in)
    port.mask.get := nocIf.byte_write
    nocIf.data_out := port.readData.asUInt
  }

  // ---------------------------------------------------------------------
  // MMIO bus port (optional, last index if enabled)
  // ---------------------------------------------------------------------
  if (conf.dMemBusRW) {
    val busIdx = 1 + numNocPorts
    val busPort = sram.readwritePorts(busIdx)
    busPort.address := io.bus.addr
    busPort.enable := io.bus.enable
    busPort.isWrite := io.bus.enable && io.bus.byte_write.asUInt.orR
    busPort.writeData := split(io.bus.data_in)
    busPort.mask.get := io.bus.byte_write
    io.bus.data_out := busPort.readData.asUInt
  } else {
    io.bus.data_out := 0.U
  }
}

package flexpret.core

import chisel3._
import chisel3.util._
import flexpret.core.noc._

/**
  * Core-local portal translation unit:
  *   - owns portal lookup tables and configuration;
  *   - translates send-window writes through the reverse lookup;
  *   - translates received Data messages into local DSPM writes.
  *
  * It does not know about NoC routing/ports, thread IDs, or signals.
  */
class PortalUnit(
    val number_neighbor_nocs: Int = 4,
    val data_width: Int = 32,
    val debug: Boolean = false
)(implicit conf: FlexpretConfiguration) extends Module {
  require(number_neighbor_nocs > 0, "number_neighbor_nocs must be positive")

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PortalConfigCmd(
      PortalConfig.PortalIdWidth,
      PortalConfig.AddrWidth,
      PortalConfig.SizeBitsWidth,
      PortalConfig.DirectionWidth
    )))

    val txLookupReq  = Input(Valid(new PortalTxLookupReq(PortalConfig.AddrWidth)))
    val txLookupResp = Output(new PortalTxLookupResp(
      PortalConfig.PortalIdWidth,
      PortalConfig.PortalOffsetWidth,
      PortalConfig.DirectionWidth
    ))

    val rxMessages = Input(Vec(number_neighbor_nocs, new NocRxMessage(
      PortalConfig.PortalIdWidth,
      PortalConfig.PortalOffsetWidth,
      data_width
    )))

    // towards the local memory patch (this module drives memory request fields)
    val memory = Vec(number_neighbor_nocs, Flipped(new MemoryInterface()))

    val portal_miss = if (debug) Some(Output(Vec(number_neighbor_nocs, Bool()))) else None
  })

  // Keep memory ports idle by default; RX writes override on a successful lookup.
  for (m <- 0 until number_neighbor_nocs) {
    io.memory(m).addr       := 0.U
    io.memory(m).enable     := false.B
    io.memory(m).byte_write := VecInit(Seq.fill(4)(false.B))
    io.memory(m).data_in    := 0.U
  }

  def toAddrWidth(value: UInt, targetWidth: Int): UInt = {
    if (value.getWidth >= targetWidth) value(targetWidth - 1, 0)
    else value.pad(targetWidth)
  }

  val tableMaxPortalSizeBits = math.min(PortalConfig.MaxPortalSizeBits, conf.dMemAddrBits)
  val portalTables = Module(new PortalLookupTables(
    numSets           = 128,
    numWays           = 4,
    idWidth           = PortalConfig.PortalIdWidth,
    recvAddrWidth     = conf.dMemAddrBits,
    sendAddrWidth     = PortalConfig.SendPortalAddrBits,
    numLookupPorts    = number_neighbor_nocs,
    maxPortalSizeBits = tableMaxPortalSizeBits,
    targetDirWidth    = PortalConfig.DirectionWidth
  ))

  portalTables.io.cfg.valid := io.cfg.valid
  portalTables.io.cfg.bits  := io.cfg.bits
  io.cfg.ready              := portalTables.io.cfg.ready

  // ==========================================================================
  // TX reverse lookup
  // ==========================================================================
  val sendWindowBase = PortalConfig.SendPortalBaseAddr.U(32.W)
  val sendWindowEnd  = PortalConfig.SendPortalEndAddr.U(32.W)
  val txInWindow =
    (io.txLookupReq.bits.addr >= sendWindowBase) &&
    (io.txLookupReq.bits.addr < sendWindowEnd)

  portalTables.io.txLookup.valid := io.txLookupReq.valid && txInWindow
  portalTables.io.txLookup.targetAddr :=
    (io.txLookupReq.bits.addr - sendWindowBase)(PortalConfig.SendPortalAddrBits - 1, 0)

  io.txLookupResp.valid     := portalTables.io.txLookup.validOut
  io.txLookupResp.hit       := portalTables.io.txLookup.hit
  io.txLookupResp.targetDir := portalTables.io.txLookup.targetDir
  io.txLookupResp.portalId  := portalTables.io.txLookup.portalId
  io.txLookupResp.offset    := portalTables.io.txLookup.offset

  // ==========================================================================
  // RX forward lookup -> local memory writes
  // ==========================================================================
  for (i <- 0 until number_neighbor_nocs) {
    val rxValid = io.rxMessages(i).valid &&
      (io.rxMessages(i).payload.kind === NocFlitType.Data)

    // Cycle 0: issue the forward portal lookup using this NoC's dedicated lookup port.
    portalTables.io.rxLookup(i).valid    := rxValid
    portalTables.io.rxLookup(i).portalId := io.rxMessages(i).payload.id

    // Register payload and offset by one cycle to align with lookup latency.
    val s1_data   = RegEnable(io.rxMessages(i).payload.data, rxValid)
    val s1_offset = RegEnable(io.rxMessages(i).payload.offset, rxValid)

    val rxValidOut = portalTables.io.rxLookup(i).validOut
    val rxHit      = portalTables.io.rxLookup(i).hit
    if (debug) {
      io.portal_miss.get(i) := rxValidOut && !rxHit
    }

    // Cycle 1: write translated address + payload into the matching local memory port.
    when(rxValidOut && rxHit) {
      val offset = toAddrWidth(s1_offset, conf.dMemAddrBits)
      val finalByteAddr = portalTables.io.rxLookup(i).baseAddr + offset
      io.memory(i).addr       := finalByteAddr(conf.dMemAddrBits - 1, 2) // word-aligned
      io.memory(i).enable     := true.B
      io.memory(i).data_in    := s1_data
      io.memory(i).byte_write := VecInit(Seq.fill(4)(true.B))
    }
  }
}

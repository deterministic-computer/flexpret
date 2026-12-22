package flexpret.core.noc

import chisel3._
import chisel3.util._
import flexpret.core.{FlexpretConfiguration, MemoryInterface}
import flexpret.noc.CoreInterface

/**
  * Core-side NoC controller:
  *   - RX: forward portal lookup (portalId -> baseAddr) and local memory writes.
  *   - TX: write address -> reverse lookup (portalId, offset) -> destination lookup
  *         (portalId -> target neighbor direction) -> NoC route resolution -> TX queue.
  *   - Portal configuration is received through the unified CSR interface.
  */
class NoCCoreControl(
    val data_width: Int = 32,
    val number_neighbor_nocs: Int = 4,
    val number_neighbor_cores: Int = 8,
    val coreX: Int = 1,
    val coreY: Int = 1,
    val gridWidth: Int = 3,
    val gridHeight: Int = 3,
    val debug: Boolean = false
)(implicit conf: FlexpretConfiguration) extends Module {
  require(number_neighbor_nocs == 4, "grid routing assumes four adjacent NoC ports per core")
  require(coreX >= 0 && coreX < gridWidth, "coreX must be inside the core grid")
  require(coreY >= 0 && coreY < gridHeight, "coreY must be inside the core grid")

  val io = IO(new Bundle {
    // towards the local memory patch (this module drives memory request fields)
    val memory = Vec(number_neighbor_nocs, Flipped(new MemoryInterface()))
    // towards the noc node (this module drives data_in_* and receives enable/data_out_*)
    val noc = Vec(number_neighbor_nocs, Flipped(new CoreInterface()))
    // unified CSR-facing control interface (portal config + MMIO-compatible writes)
    val csr = new NoCCoreCSRIO(
      PortalConfig.PortalIdWidth,
      PortalConfig.AddrWidth,
      PortalConfig.SizeBitsWidth,
      3
    )
    // Debug-only per-RX-port lookup miss indicators; final reporting mechanism is TBD.
    val portal_miss = if (debug) Some(Output(Vec(number_neighbor_nocs, Bool()))) else None
  })

  // Keep memory ports idle by default; RX writes override on a successful lookup.
  for (m <- 0 until number_neighbor_nocs) {
    io.memory(m).addr       := 0.U
    io.memory(m).enable     := false.B
    io.memory(m).byte_write := VecInit(Seq.fill(4)(false.B))
    io.memory(m).data_in    := 0.U
  }

  // Resize an address/offset to the local data-memory address width.
  def toAddrWidth(value: UInt, targetWidth: Int): UInt = {
    if (value.getWidth >= targetWidth) value(targetWidth - 1, 0)
    else value.pad(targetWidth)
  }

  // Worst case: one forward lookup per NoC RX path, plus reverse/destination for core TX.
  val tableMaxPortalSizeBits = math.min(PortalConfig.MaxPortalSizeBits, conf.dMemAddrBits)
  val portalTables = Module(new PortalLookupTables(
    numSets           = 128,
    numWays           = 4,
    idWidth           = PortalConfig.PortalIdWidth,
    recvAddrWidth     = conf.dMemAddrBits,
    sendAddrWidth     = PortalConfig.SendPortalAddrBits,
    numLookupPorts    = number_neighbor_nocs,
    maxPortalSizeBits = tableMaxPortalSizeBits,
    targetDirWidth    = 3
  ))

  portalTables.io.cfg.valid := io.csr.portalCfg.valid
  portalTables.io.cfg.bits  := io.csr.portalCfg.bits
  io.csr.portalCfg.ready    := portalTables.io.cfg.ready

  // ==========================================================================
  // 1. TX Path: MMIO-compatible write -> reverse lookup -> dest lookup -> route -> NoC
  // ==========================================================================
  val txBufferDepth = 4 * number_neighbor_nocs

  // Which core-side NoC ports exist at this grid position.
  val portAvailableMask = NoCRouteResolver.portAvailableMask(coreX, coreY, gridWidth, gridHeight)
  val portAvailable = VecInit((0 until 4).map { p =>
    if (((portAvailableMask >> p) & 1) != 0) true.B else false.B
  })

  class TransmissionJobs extends Bundle {
    val targetLocalId = UInt(2.W) // destination core port inside the selected NoC node
    val viaNoC        = UInt(log2Ceil(number_neighbor_nocs).W)
    val targetPortal  = UInt(PortalConfig.PortalIdWidth.W)
    val portalOffset  = UInt(PortalConfig.PortalOffsetWidth.W)
    val data          = UInt(data_width.W)
  }

  // The NoC can be busy, so outgoing transactions are queued in the circular buffer.
  val txBuffer = Module(new CircularBuffer(new TransmissionJobs, depth = txBufferDepth))

  val routeResolver = Module(new NoCRouteResolver)
  routeResolver.io.portAvailable := portAvailable.asUInt
  routeResolver.io.dir           := portalTables.io.txDestLookup.targetDir

  val txIdle :: txIssueRev :: txWaitRev :: txIssueDest :: txWaitDest :: txEnqueue :: Nil = Enum(6)
  val txState = RegInit(txIdle)

  val txReqAddr          = RegInit(0.U(PortalConfig.SendPortalAddrBits.W))
  val txReqData          = RegInit(0.U(data_width.W))
  val txResPortalId      = RegInit(0.U(PortalConfig.PortalIdWidth.W))
  val txResOffset        = RegInit(0.U(PortalConfig.PortalOffsetWidth.W))
  val txResViaNoC        = RegInit(0.U(log2Ceil(number_neighbor_nocs).W))
  val txResTargetLocalId = RegInit(0.U(2.W))

  // Default lookup/TX queue signals.
  portalTables.io.txLookup.valid      := false.B
  portalTables.io.txLookup.targetAddr := txReqAddr
  portalTables.io.txDestLookup.valid  := false.B
  portalTables.io.txDestLookup.portalId := txResPortalId

  txBuffer.io.enq.valid             := false.B
  txBuffer.io.enq.bits.targetLocalId := txResTargetLocalId
  txBuffer.io.enq.bits.viaNoC        := txResViaNoC
  txBuffer.io.enq.bits.targetPortal  := txResPortalId
  txBuffer.io.enq.bits.portalOffset  := txResOffset
  txBuffer.io.enq.bits.data          := txReqData

  io.csr.write.ready := txState === txIdle

  val sendWindowBase = PortalConfig.SendPortalBaseAddr.U(32.W)
  val sendWindowEnd  = PortalConfig.SendPortalEndAddr.U(32.W)
  val writeInSendWindow =
    (io.csr.write.bits.addr >= sendWindowBase) &&
    (io.csr.write.bits.addr < sendWindowEnd)

  when(txState === txIdle) {
    when(io.csr.write.valid) {
      when(writeInSendWindow) {
        txReqAddr := (io.csr.write.bits.addr - sendWindowBase)(PortalConfig.SendPortalAddrBits - 1, 0)
        txReqData := io.csr.write.bits.data
        txState   := txIssueRev
      }
    }
  }.elsewhen(txState === txIssueRev) {
    portalTables.io.txLookup.valid      := true.B
    portalTables.io.txLookup.targetAddr := txReqAddr
    txState := txWaitRev
  }.elsewhen(txState === txWaitRev) {
    when(portalTables.io.txLookup.hit) {
      txResPortalId := portalTables.io.txLookup.portalId
      txResOffset   := portalTables.io.txLookup.offset
      txState       := txIssueDest
    }.otherwise {
      txState := txIdle
    }
  }.elsewhen(txState === txIssueDest) {
    portalTables.io.txDestLookup.valid    := true.B
    portalTables.io.txDestLookup.portalId := txResPortalId
    txState := txWaitDest
  }.elsewhen(txState === txWaitDest) {
    when(portalTables.io.txDestLookup.hit && routeResolver.io.routeValid) {
      txResViaNoC        := routeResolver.io.viaNoC
      txResTargetLocalId := routeResolver.io.targetLocalId
      txState            := txEnqueue
    }.otherwise {
      txState := txIdle
    }
  }.elsewhen(txState === txEnqueue) {
    txBuffer.io.enq.valid := true.B
    when(txBuffer.io.enq.ready) {
      txState := txIdle
    }
  }

  // Default all NoC outputs to idle; the dequeued job drives the selected NoC port.
  for (n <- 0 until number_neighbor_nocs) {
    io.noc(n).data_in_valid               := false.B
    io.noc(n).data_in_request_target_core := 0.U
    io.noc(n).data_in_target_portal       := 0.U
    io.noc(n).data_in_portal_offset       := 0.U
    io.noc(n).data_in                     := 0.U
  }
  txBuffer.io.deq.ready := false.B

  // Drive outgoing request lines to the external NoC node; pop when granted.
  when(txBuffer.io.deq.valid) {
    val via_noc = txBuffer.io.deq.bits.viaNoC
    io.noc(via_noc).data_in_valid               := true.B
    io.noc(via_noc).data_in_request_target_core := txBuffer.io.deq.bits.targetLocalId
    io.noc(via_noc).data_in_target_portal       := txBuffer.io.deq.bits.targetPortal
    io.noc(via_noc).data_in_portal_offset       := txBuffer.io.deq.bits.portalOffset
    io.noc(via_noc).data_in                     := txBuffer.io.deq.bits.data
    txBuffer.io.deq.ready                       := io.noc(via_noc).enable
  }

  // ==========================================================================
  // 2. RX Path: External NoC Node -> Forward Lookup -> Local Memory
  // ==========================================================================
  for (i <- 0 until number_neighbor_nocs) {
    val rxValid = io.noc(i).data_out_present

    // Cycle 0: issue the forward portal lookup using this NoC's dedicated lookup port.
    portalTables.io.rxLookup(i).valid    := rxValid
    portalTables.io.rxLookup(i).portalId := io.noc(i).data_out_target_portal

    // Register payload and offset by one cycle to align with lookup latency.
    val s1_data   = RegEnable(io.noc(i).data_out, rxValid)
    val s1_offset = RegEnable(io.noc(i).data_out_portal_offset, rxValid)

    val rxValidOut = portalTables.io.rxLookup(i).validOut
    val rxHit      = portalTables.io.rxLookup(i).hit
    if (debug) {
      io.portal_miss.get(i) := rxValidOut && !rxHit
    }

    // Cycle 1: write translated address + payload into the matching local memory port.
    // Distinct channels target distinct regions by programming-model / compiler guarantee,
    // so concurrent same-address writes do not need hardware arbitration here.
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

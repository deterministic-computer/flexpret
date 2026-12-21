package flexpret.core.noc

import chisel3._
import chisel3.util._
import flexpret.core.noc.{CircularBuffer, SetAssocPortalTable}
import flexpret.core.{DataMemBusIO, FlexpretConfiguration, MemoryInterface}
import flexpret.noc.CoreInterface

class PortalCfgIO(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val addrWidth: Int = 32
) extends Bundle {
  val valid      = Input(Bool())
  val ready      = Output(Bool())
  val invalidate = Input(Bool())
  val portalId   = Input(UInt(idWidth.W))
  val baseAddr   = Input(UInt(addrWidth.W))
  val sizeBits   = Input(UInt(PortalConfig.SizeBitsWidth.W))
  val bucketFull = Output(Bool())
}

class CSRControlInput(
    val number_of_neighbor_cores: Int = 8,
    val dataWidth: Int = 32,
    val addrWidth: Int = 32
) extends Bundle {
  val data_in_valid       = Input(Bool())
  // 3-bit neighbor direction code: 0=N, 1=NE, 2=E, 3=SE, 4=S, 5=SW, 6=W, 7=NW.
  val data_in_target_dir  = Input(UInt(log2Ceil(number_of_neighbor_cores).W))
  val data_in_target_addr = Input(UInt(addrWidth.W))
  val data_in                     = Input(UInt(dataWidth.W))

  val stall_core                  = Output(Bool())
}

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
    // towards the noc node (Flipped: this module drives data_in_* and receives enable/data_out_*)
    val noc = Vec(number_neighbor_nocs, Flipped(new CoreInterface()))
    // towards the CSR control inside the exe stage
    val csr_control = new CSRControlInput(number_neighbor_cores, data_width, conf.dMemAddrBits)
    // towards the CSR control, but for control (configuring portals) instead of data
    val portal_cfg = new PortalCfgIO(idWidth = PortalConfig.PortalIdWidth, addrWidth = conf.dMemAddrBits)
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

  // Worst case: one forward lookup per NoC RX path, plus one reverse lookup from the core TX path.
  val tableMaxPortalSizeBits = math.min(PortalConfig.MaxPortalSizeBits, conf.dMemAddrBits)
  val lookupTable = Module(new SetAssocPortalTable(
    numSets           = 128, // 128 sets x 4 ways = 512 entries
    numWays           = 4,
    idWidth           = PortalConfig.PortalIdWidth,
    addrWidth         = conf.dMemAddrBits,
    numLookupPorts    = number_neighbor_nocs,
    maxPortalSizeBits = tableMaxPortalSizeBits
  ))

  lookupTable.io.cfg <> io.portal_cfg

  // Resize an address/offset to the local data-memory address width.
  def toAddrWidth(value: UInt, targetWidth: Int): UInt = {
    if (value.getWidth >= targetWidth) value(targetWidth - 1, 0)
    else value.pad(targetWidth)
  }

  // ==========================================================================
  // 1. TX Path: Core CSR -> route resolve + reverse lookup -> CircularBuffer -> NoC
  // ==========================================================================
  val txBufferDepth = 4 * number_neighbor_nocs

  // Which core-side NoC ports exist at this grid position.
  val portAvailableMask = NoCRouteResolver.portAvailableMask(coreX, coreY, gridWidth, gridHeight)
  val portAvailable = VecInit((0 until 4).map { p =>
    if (((portAvailableMask >> p) & 1) != 0) true.B else false.B
  })

  val routeResolver = Module(new NoCRouteResolver)
  routeResolver.io.dir           := io.csr_control.data_in_target_dir
  routeResolver.io.portAvailable := portAvailable.asUInt

  class TransmissionJobs extends Bundle {
    val targetLocalId = UInt(2.W) // destination core port inside the selected NoC node
    val viaNoC        = UInt(log2Ceil(number_neighbor_nocs).W)
    val targetPortal  = UInt(PortalConfig.PortalIdWidth.W)
    val portalOffset  = UInt(PortalConfig.PortalOffsetWidth.W)
    val data          = UInt(data_width.W)
  }

  class PendingTx extends Bundle {
    val targetLocalId = UInt(2.W)
    val viaNoC        = UInt(log2Ceil(number_neighbor_nocs).W)
    val routeValid    = Bool()
    val data          = UInt(data_width.W)
  }

  // The NoC can be busy, so outgoing transactions are queued in the circular buffer.
  val txBuffer = Module(new CircularBuffer(new TransmissionJobs, depth = txBufferDepth))

  // Route resolution and reverse lookup are combinational / one-cycle; register the
  // accompanying request fields so they align with the lookup result next cycle.
  val txPendingValid = RegNext(io.csr_control.data_in_valid, false.B)
  val txPending      = Reg(new PendingTx)
  when(io.csr_control.data_in_valid) {
    txPending.viaNoC        := routeResolver.io.viaNoC
    txPending.targetLocalId := routeResolver.io.targetLocalId
    txPending.routeValid    := routeResolver.io.routeValid
    txPending.data          := io.csr_control.data_in
  }

  lookupTable.io.txLookup.valid      := io.csr_control.data_in_valid
  lookupTable.io.txLookup.targetAddr := io.csr_control.data_in_target_addr

  val txPendingAccepted = txPendingValid && txPending.routeValid
  txBuffer.io.enq.valid := txPendingAccepted && lookupTable.io.txLookup.hit
  txBuffer.io.enq.bits.targetLocalId := txPending.targetLocalId
  txBuffer.io.enq.bits.viaNoC        := txPending.viaNoC
  txBuffer.io.enq.bits.targetPortal  := lookupTable.io.txLookup.portalId
  txBuffer.io.enq.bits.portalOffset  := lookupTable.io.txLookup.offset
  txBuffer.io.enq.bits.data          := txPending.data

  // Include the in-flight lookup request when deciding whether to stall the core.
  val effectiveCount = txBuffer.io.count + txPendingValid.asUInt
  io.csr_control.stall_core := effectiveCount >= (txBufferDepth - 1).U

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
    lookupTable.io.rxLookup(i).valid    := rxValid
    lookupTable.io.rxLookup(i).portalId := io.noc(i).data_out_target_portal

    // Register payload and offset by one cycle to align with lookup latency.
    val s1_data   = RegEnable(io.noc(i).data_out, rxValid)
    val s1_offset = RegEnable(io.noc(i).data_out_portal_offset, rxValid)

    val rxValidOut = lookupTable.io.rxLookup(i).validOut
    val rxHit      = lookupTable.io.rxLookup(i).hit
    if (debug) {
      io.portal_miss.get(i) := rxValidOut && !rxHit
    }

    // Cycle 1: write translated address + payload into the matching local memory port.
    // Distinct channels target distinct regions by programming-model / compiler guarantee,
    // so concurrent same-address writes do not need hardware arbitration here.
    when(rxValidOut && rxHit) {
      val offset = toAddrWidth(s1_offset, conf.dMemAddrBits)
      val finalByteAddr = lookupTable.io.rxLookup(i).baseAddr + offset
      io.memory(i).addr       := finalByteAddr(conf.dMemAddrBits - 1, 2) // word-aligned
      io.memory(i).enable     := true.B
      io.memory(i).data_in    := s1_data
      io.memory(i).byte_write := VecInit(Seq.fill(4)(true.B))
    }
  }
}

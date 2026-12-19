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
  val data_in_valid               = Input(Bool())
  val data_in_request_target_core = Input(UInt(log2Ceil(number_of_neighbor_cores).W))
  val data_in_target_addr         = Input(UInt(addrWidth.W))
  val data_in                     = Input(UInt(dataWidth.W))

  val stall_core                  = Output(Bool())
}

class NoCCoreControl(
    val data_width: Int = 32,
    val number_neighbor_nocs: Int = 4,
    val number_neighbor_cores: Int = 8
)(implicit conf: FlexpretConfiguration) extends Module {
  val io = IO(new Bundle {
    // towards the local memory patch
    val memory = Vec(number_neighbor_nocs, new MemoryInterface())
    // towards the noc node
    val noc = Vec(number_neighbor_nocs, new CoreInterface())
    // towards the CSR control inside the exe stage
    val csr_control = new CSRControlInput(number_neighbor_nocs, data_width, conf.dMemAddrBits)
    // towards the CSR control, but for control (configuring portals) instead of data
    val portal_cfg = new PortalCfgIO(idWidth = PortalConfig.PortalIdWidth, addrWidth = conf.dMemAddrBits)
  })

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

  // RX lookup paths are not wired up yet; keep them idle until the NoC RX path is implemented.
  for (p <- 0 until number_neighbor_nocs) {
    lookupTable.io.rxLookup(p).valid    := false.B
    lookupTable.io.rxLookup(p).portalId := 0.U
  }

  // ==========================================================================
  // 1. TX Path: Core CSR -> reverse lookup -> CircularBuffer -> External NoC Node
  // ==========================================================================
  val txBufferDepth = 4 * number_neighbor_nocs

  class TransmissionJobs extends Bundle {
    val targetCore   = UInt(log2Ceil(number_neighbor_nocs).W)
    val viaNoC       = UInt(log2Ceil(number_neighbor_nocs).W)
    val targetPortal = UInt(PortalConfig.PortalIdWidth.W)
    val portalOffset = UInt(PortalConfig.PortalOffsetWidth.W)
    val data         = UInt(data_width.W)
  }

  class PendingTx extends Bundle {
    val targetCore = UInt(log2Ceil(number_neighbor_nocs).W)
    val viaNoC     = UInt(log2Ceil(number_neighbor_nocs).W)
    val data       = UInt(data_width.W)
  }

  // The NoC can be busy, so outgoing transactions are queued in the circular buffer.
  val txBuffer = Module(new CircularBuffer(new TransmissionJobs, depth = txBufferDepth))

  // Reverse lookup is one cycle; register the accompanying request fields for alignment.
  val txPendingValid = RegNext(io.csr_control.data_in_valid, false.B)
  val txPending      = Reg(new PendingTx)
  when(io.csr_control.data_in_valid) {
    // TODO: improve / fix NoC selection; there are two paths to a neighbor core for load balancing.
    txPending.viaNoC     := io.csr_control.data_in_request_target_core(0, 2)
    txPending.targetCore := io.csr_control.data_in_request_target_core(2, 4)
    txPending.data       := io.csr_control.data_in
  }

  lookupTable.io.txLookup.valid      := io.csr_control.data_in_valid
  lookupTable.io.txLookup.targetAddr := io.csr_control.data_in_target_addr

  txBuffer.io.enq.valid := txPendingValid && lookupTable.io.txLookup.hit
  txBuffer.io.enq.bits.targetCore   := txPending.targetCore
  txBuffer.io.enq.bits.viaNoC       := txPending.viaNoC
  txBuffer.io.enq.bits.targetPortal := lookupTable.io.txLookup.portalId
  txBuffer.io.enq.bits.portalOffset := lookupTable.io.txLookup.offset
  txBuffer.io.enq.bits.data         := txPending.data

  // Include the in-flight lookup request when deciding whether to stall the core.
  val effectiveCount = txBuffer.io.count + txPendingValid.asUInt
  io.csr_control.stall_core := effectiveCount >= (txBufferDepth - 1).U

  // Drive outgoing request lines to the external NoC node; pop when granted.
  // TODO: think about whether target core resolution belongs at enqueue time instead.
  when(txBuffer.io.deq.valid) {
    val via_noc = txBuffer.io.deq.bits.viaNoC
    io.noc(via_noc).data_in_valid               := true.B
    io.noc(via_noc).data_in_request_target_core := txBuffer.io.deq.bits.targetCore
    io.noc(via_noc).data_in_target_portal       := txBuffer.io.deq.bits.targetPortal
    io.noc(via_noc).data_in_portal_offset       := txBuffer.io.deq.bits.portalOffset
    io.noc(via_noc).data_in                     := txBuffer.io.deq.bits.data
    txBuffer.io.deq.ready                       := io.noc(via_noc).enable
  }

  /*

  // ==========================================================================
  // 2. RX Path: External NoC Node -> Forward Lookup -> Local dmem
  // ==========================================================================

  // Cycle 0: Issue lookup when external NoC delivers a flit to this core.
  val rxValid = io.noc_node.data_out_present
  lookupTable.io.rxLookup(0).valid    := rxValid
  lookupTable.io.rxLookup(0).portalId := io.noc_node.data_out_target_portal

  // Register payload and offset by 1 cycle to align with lookup latency.
  val s1_data   = RegEnable(io.noc_node.data_out, rxValid)
  val s1_offset = RegEnable(io.noc_node.data_out_portal_offset, rxValid)

  // Cycle 1: Write translated address + payload into local memory.
  io.dmem.driveDefaultsFlipped()
  io.portal_miss := lookupTable.io.rxLookup(0).validOut && !lookupTable.io.rxLookup(0).hit

  when(lookupTable.io.rxLookup(0).validOut && lookupTable.io.rxLookup(0).hit) {
    val finalByteAddr = lookupTable.io.rxLookup(0).baseAddr + s1_offset.pad(conf.dMemAddrBits)
    io.dmem.addr       := finalByteAddr(conf.dMemAddrBits - 1, 2) // Word-aligned address
    io.dmem.enable     := true.B
    io.dmem.data_in    := s1_data
    io.dmem.byte_write := VecInit(Seq.fill(4)(true.B))
  }
  */
}

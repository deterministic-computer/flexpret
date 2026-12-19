package flexpret.core.noc

import chisel3._
import chisel3.util._
import flexpret.core.noc.{CircularBuffer, SetAssocPortalTable}
import flexpret.core.{DataMemBusIO, FlexpretConfiguration, MemoryInterface}
import flexpret.noc.CoreInterface

class PortalCfgIO(val idWidth: Int = 14, val addrWidth: Int = 32) extends Bundle {
  val valid      = Input(Bool())
  val ready      = Output(Bool())
  val invalidate = Input(Bool())
  val portalId   = Input(UInt(idWidth.W))
  val baseAddr   = Input(UInt(addrWidth.W))
  val bucketFull = Output(Bool())
}

class CSRControlInput(val number_of_neighbor_cores: Int = 8, val dataWidth: Int = 32) extends Bundle {
  val data_in_valid               = Input(Bool())
  val data_in_request_target_core = Input(UInt(log2Ceil(number_of_neighbor_cores).W))
  val data_in_target_portal       = Input(UInt(30.W)) // [29:16] = portalId, [15:0] = offset
  val data_in                     = Input(UInt(dataWidth.W))

  val stall_core                  = Output(Bool())
}

class NoCCoreControl(val data_width: Int = 32, val number_neighbor_nocs: Int = 4, val number_neighbor_cores: Int = 8)(implicit conf: FlexpretConfiguration) extends  Module {
  val io = IO(new Bundle {
    // towards the local memory patch
    val memory = Vec(number_neighbor_nocs, new MemoryInterface())
    // towards the noc node
    val noc = Vec(number_neighbor_nocs, new CoreInterface())
    // towards the CSR control inside the exe stage
    val csr_control = new CSRControlInput(number_neighbor_nocs, data_width)
    // towards the CSR control, but for control (configuring portals) instead of data
    val portal_cfg  = new PortalCfgIO(idWidth = 14, addrWidth = conf.dMemAddrBits)
  })

  // worst-case we need to perform 4 look ups at the same time. 4  (mem writes) for incoming data from the nocs, 1 from the core
  val lookupTable = Module(new SetAssocPortalTable(
    numSets   = 128, // 128 sets x 4 ways = 512 entries (2.5 KB BRAM)
    numWays   = 4,
    idWidth   = 14,
    addrWidth = conf.dMemAddrBits
  ))

  lookupTable.io.cfg <> io.portal_cfg


  // ==========================================================================
  // 1. TX Path: Core CSR -> CircularBuffer -> External NoC Node
  // ==========================================================================

  class TransmissionJobs extends Bundle {
    val targetCore   = UInt(log2Ceil(number_neighbor_nocs).W)
    val viaNoC       = UInt(log2Ceil(number_neighbor_nocs).W)
    val targetPortal = UInt(14.W)
    val portalOffset = UInt(16.W)
    val data         = UInt(data_width.W)
  }

  // the reason for needing the buffer is because the NoC can be used by other cores so its not guaranteed that we
  // can send the data every cycle
  val txBuffer = Module(new CircularBuffer(new TransmissionJobs, depth = 4 * number_neighbor_nocs))


  // Assert stall 1 cycle early (when 1 slot remains) so in-flight CSR writes land safely
  io.csr_control.stall_core := txBuffer.io.almostFull

  txBuffer.io.enq.valid             := io.csr_control.data_in_valid
  when(io.csr_control.data_in_valid) {
    // TODO: this logic needs to be improved / fixed, because here we decide over which NoC node we send it to
    // the particular neighbor core. There are always two paths to one, we can load balance them over the two nocs
    txBuffer.io.enq.bits.viaNoC := io.csr_control.data_in_request_target_core(0, 2)
    txBuffer.io.enq.bits.targetCore   := io.csr_control.data_in_request_target_core(2, 4)
    txBuffer.io.enq.bits.targetPortal := io.csr_control.data_in_target_portal(29, 16)

    // TODO: here we need to do a look up to get the base-address of this portal so we can derive the offset
    txBuffer.io.enq.bits.portalOffset := io.csr_control.data_in_target_portal(15, 0)
    txBuffer.io.enq.bits.data         := io.csr_control.data_in
  }

  // Drive outgoing request lines to the external NoC node; pop when granted - noc node that the value should
  // be delivered to
  // TODO: think about if its better to figure out the target core here in when inserting into the send queue
  when(txBuffer.io.deq.valid) {
    val via_noc = txBuffer.io.deq.bits.viaNoC;
    io.noc(via_noc).data_in_valid               := true.B
    io.noc(via_noc).data_in_request_target_core := txBuffer.io.deq.bits.targetCore
    io.noc(via_noc).data_in_target_portal       := txBuffer.io.deq.bits.targetPortal
    io.noc(via_noc).data_in_portal_offset       := txBuffer.io.deq.bits.portalOffset
    io.noc(via_noc).data_in                     := txBuffer.io.deq.bits.data
    txBuffer.io.deq.ready                   := io.noc(via_noc).enable
  }

  /*


  // ==========================================================================
  // 2. RX Path: External NoC Node -> 4-Way Portal Lookup -> Local dmem
  // ==========================================================================


  // Cycle 0: Issue BRAM lookup when external NoC delivers a flit to this core
  val rxValid = io.noc_node.data_out_present
  lookupTable.io.lookup.valid    := rxValid
  lookupTable.io.lookup.portalId := io.noc_node.data_out_target_portal
  lookupTable.io.lookup.offset   := io.noc_node.data_out_portal_offset.pad(conf.dMemAddrBits)

  // Register payload by 1 cycle to align with SyncReadMem read latency
  val s1_data = RegEnable(io.noc_node.data_out, rxValid)

  // Cycle 1: Write translated address + payload into local DataMemBusIO
  io.dmem.driveDefaultsFlipped()
  io.portal_miss := lookupTable.io.lookup.validOut && !lookupTable.io.lookup.hit

  when(lookupTable.io.lookup.validOut && lookupTable.io.lookup.hit) {
    val finalByteAddr = lookupTable.io.lookup.finalAddr
    io.dmem.addr       := finalByteAddr(conf.dMemAddrBits - 1, 2) // Word-aligned address
    io.dmem.enable     := true.B
    io.dmem.data_in    := s1_data
    io.dmem.byte_write := VecInit(Seq.fill(4)(true.B))
  }
  */

}
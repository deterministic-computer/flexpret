import chisel3._
import chisel3.util._
import flexpret.core.noc.{CircularBuffer, SetAssocPortalTable}
import flexpret.core.{DataMemBusIO, FlexpretConfiguration}
import flexpret.noc.CoreInterface

class PortalCfgIO(val idWidth: Int = 14, val addrWidth: Int = 32) extends Bundle {
  val valid      = Input(Bool())
  val ready      = Output(Bool())
  val invalidate = Input(Bool())
  val portalId   = Input(UInt(idWidth.W))
  val baseAddr   = Input(UInt(addrWidth.W))
  val bucketFull = Output(Bool())
}

class CSRControlInput(val n: Int = 4, val dataWidth: Int = 32) extends Bundle {
  val data_in_valid               = Input(Bool())
  val data_in_request_target_core = Input(UInt(log2Ceil(n).W))
  val data_in_target_portal       = Input(UInt(30.W)) // [29:16] = portalId, [15:0] = offset
  val data_in                     = Input(UInt(dataWidth.W))

  val stall_core                  = Output(Bool())
}

class NoCInterface(val data_width: Int = 32, val n: Int = 4)(implicit conf: FlexpretConfiguration)
  extends Module {
  val io = IO(new Bundle {
    // External boundary towards the NoC node / router
    val noc_node    = Flipped(new CoreInterface(n, data_width))

    // Local core scratchpad Data Memory port
    val dmem        = Flipped(new DataMemBusIO)

    // Local core CSR control logic
    val csr_control = new CSRControlInput(n, data_width)

    // Runtime configuration port for this core's portal translation table
    val portal_cfg  = new PortalCfgIO(idWidth = 14, addrWidth = conf.dMemAddrBits)
    val portal_miss = Output(Bool())
  })

  // ==========================================================================
  // 1. TX Path: Core CSR -> CircularBuffer -> External NoC Node
  // ==========================================================================
  class TxFlit extends Bundle {
    val targetCore   = UInt(log2Ceil(n).W)
    val targetPortal = UInt(14.W)
    val portalOffset = UInt(16.W)
    val data         = UInt(data_width.W)
  }

  val txBuffer = Module(new CircularBuffer(new TxFlit, depth = 4))

  // Assert stall 1 cycle early (when 1 slot remains) so in-flight CSR writes land safely
  io.csr_control.stall_core := txBuffer.io.almostFull

  txBuffer.io.enq.valid             := io.csr_control.data_in_valid
  txBuffer.io.enq.bits.targetCore   := io.csr_control.data_in_request_target_core
  txBuffer.io.enq.bits.targetPortal := io.csr_control.data_in_target_portal(29, 16)
  txBuffer.io.enq.bits.portalOffset := io.csr_control.data_in_target_portal(15, 0)
  txBuffer.io.enq.bits.data         := io.csr_control.data_in

  // Drive outgoing request lines to the external NoC node; pop when granted
  io.noc_node.data_in_valid               := txBuffer.io.deq.valid
  io.noc_node.data_in_request_target_core := txBuffer.io.deq.bits.targetCore
  io.noc_node.data_in_target_portal       := txBuffer.io.deq.bits.targetPortal
  io.noc_node.data_in_portal_offset       := txBuffer.io.deq.bits.portalOffset
  io.noc_node.data_in                     := txBuffer.io.deq.bits.data
  txBuffer.io.deq.ready                   := io.noc_node.enable

  // ==========================================================================
  // 2. RX Path: External NoC Node -> 4-Way Portal Lookup -> Local dmem
  // ==========================================================================
  val lookupTable = Module(new SetAssocPortalTable(
    numSets   = 128, // 128 sets x 4 ways = 512 entries (2.5 KB BRAM)
    numWays   = 4,
    idWidth   = 14,
    addrWidth = conf.dMemAddrBits
  ))

  lookupTable.io.cfg <> io.portal_cfg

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
}
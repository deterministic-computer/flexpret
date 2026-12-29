package flexpret.core.noc

import chisel3._
import chisel3.util._
import flexpret.core.FlexpretConfiguration
import flexpret.noc.CoreInterface

/**
  * Protocol-agnostic core-side NoC transport interface.
  *
  * TX: accepts generic messages, resolves sender-local direction to a NoC port,
  *     queues them in order, and transmits the FIFO head when granted.
  * RX: exposes generic raw messages per adjacent NoC port.
  *
  * Portal/rallypoint semantics, thread IDs, and memory translation live outside
  * this module.
  */
class NoCCoreInterface(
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
    val tx = Flipped(Decoupled(new NocTxMessage(
      PortalConfig.PortalIdWidth,
      PortalConfig.PortalOffsetWidth,
      data_width,
      PortalConfig.DirectionWidth
    )))

    val rx = Vec(number_neighbor_nocs, Output(new NocRxMessage(
      PortalConfig.PortalIdWidth,
      PortalConfig.PortalOffsetWidth,
      data_width
    )))

    val noc = Vec(number_neighbor_nocs, Flipped(new CoreInterface()))
  })

  // ==========================================================================
  // TX: generic message route + ordered FIFO
  // ==========================================================================
  val txBufferDepth = 4 * number_neighbor_nocs

  val portAvailableMask = NoCRouteResolver.portAvailableMask(coreX, coreY, gridWidth, gridHeight)
  val portAvailable = VecInit((0 until 4).map { p =>
    if (((portAvailableMask >> p) & 1) != 0) true.B else false.B
  })

  class TransmissionJobs extends Bundle {
    val flitType      = UInt(NocFlitType.Width.W)
    val targetLocalId = UInt(2.W)
    val viaNoC        = UInt(log2Ceil(number_neighbor_nocs).W)
    val targetPortal  = UInt(PortalConfig.PortalIdWidth.W)
    val portalOffset  = UInt(PortalConfig.PortalOffsetWidth.W)
    val data          = UInt(data_width.W)
  }

  val txBuffer = Module(new CircularBuffer(new TransmissionJobs, depth = txBufferDepth))
  val routeResolver = Module(new NoCRouteResolver)
  routeResolver.io.portAvailable := portAvailable.asUInt
  routeResolver.io.dir           := io.tx.bits.targetDir

  io.tx.ready := txBuffer.io.enq.ready
  val txFire = io.tx.valid && io.tx.ready
  txBuffer.io.enq.valid := txFire && routeResolver.io.routeValid
  txBuffer.io.enq.bits.flitType      := io.tx.bits.payload.kind
  txBuffer.io.enq.bits.targetLocalId := routeResolver.io.targetLocalId
  txBuffer.io.enq.bits.viaNoC        := routeResolver.io.viaNoC
  txBuffer.io.enq.bits.targetPortal  := io.tx.bits.payload.id
  txBuffer.io.enq.bits.portalOffset  := io.tx.bits.payload.offset
  txBuffer.io.enq.bits.data          := io.tx.bits.payload.data

  // Default all NoC outputs to idle; the dequeued job drives the selected NoC port.
  for (n <- 0 until number_neighbor_nocs) {
    io.noc(n).data_in_valid               := false.B
    io.noc(n).data_in_request_target_core := 0.U
    io.noc(n).data_in_target_portal       := 0.U
    io.noc(n).data_in_portal_offset       := 0.U
    io.noc(n).data_in                     := 0.U
    io.noc(n).data_in_flit_type           := NocFlitType.Data
  }
  txBuffer.io.deq.ready := false.B

  when(txBuffer.io.deq.valid) {
    val via_noc = txBuffer.io.deq.bits.viaNoC
    io.noc(via_noc).data_in_valid               := true.B
    io.noc(via_noc).data_in_request_target_core := txBuffer.io.deq.bits.targetLocalId
    io.noc(via_noc).data_in_target_portal       := txBuffer.io.deq.bits.targetPortal
    io.noc(via_noc).data_in_portal_offset       := txBuffer.io.deq.bits.portalOffset
    io.noc(via_noc).data_in                     := txBuffer.io.deq.bits.data
    io.noc(via_noc).data_in_flit_type           := txBuffer.io.deq.bits.flitType
    txBuffer.io.deq.ready                       := io.noc(via_noc).enable
  }

  // ==========================================================================
  // RX: expose generic raw messages per NoC port
  // ==========================================================================
  for (i <- 0 until number_neighbor_nocs) {
    io.rx(i).valid := io.noc(i).data_out_present
    io.rx(i).payload.kind   := io.noc(i).data_out_flit_type
    io.rx(i).payload.id     := io.noc(i).data_out_target_portal
    io.rx(i).payload.offset := io.noc(i).data_out_portal_offset
    io.rx(i).payload.data   := io.noc(i).data_out
  }
}

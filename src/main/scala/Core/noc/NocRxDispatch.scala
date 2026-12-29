package flexpret.core.noc

import chisel3._
import chisel3.util._

/**
  * Splits raw RX messages into protocol branches.
  *
  * Data messages go directly to PortalUnit (which has a one-cycle lookup).
  * Signal events are delayed one cycle so their path has the same latency as
  * the portal lookup, preserving write-before-signal ordering at the receiver.
  */
class NocRxDispatch(
    val number_neighbor_nocs: Int = 4,
    val data_width: Int = 32
) extends Module {
  require(number_neighbor_nocs > 0, "number_neighbor_nocs must be positive")

  val io = IO(new Bundle {
    val rxMessages = Input(Vec(number_neighbor_nocs, new NocRxMessage(
      PortalConfig.PortalIdWidth,
      PortalConfig.PortalOffsetWidth,
      data_width
    )))

    val dataMessages = Vec(number_neighbor_nocs, Output(new NocRxMessage(
      PortalConfig.PortalIdWidth,
      PortalConfig.PortalOffsetWidth,
      data_width
    )))

    val signalEvents = Vec(number_neighbor_nocs, Output(new NocSignalEvent(
      PortalConfig.RallypointIdWidth
    )))
  })

  for (i <- 0 until number_neighbor_nocs) {
    val rx = io.rxMessages(i)
    val isData = rx.valid && (rx.payload.kind === NocFlitType.Data)
    val isSignal = rx.valid && (rx.payload.kind === NocFlitType.Signal)

    io.dataMessages(i).valid := isData
    io.dataMessages(i).payload := rx.payload

    io.signalEvents(i).valid := RegNext(isSignal, false.B)
    io.signalEvents(i).id    := RegEnable(rx.payload.id, isSignal)
  }
}

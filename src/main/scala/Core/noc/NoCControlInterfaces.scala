package flexpret.core.noc

import chisel3._
import chisel3.util._

/** Command used to configure one portal entry (send or receive). */
class PortalConfigCmd(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val addrWidth: Int = PortalConfig.AddrWidth,
    val sizeBitsWidth: Int = PortalConfig.SizeBitsWidth,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Bundle {
  val isSend    = Bool()
  val invalidate = Bool()
  val portalId  = UInt(idWidth.W)
  val baseAddr  = UInt(addrWidth.W)
  val sizeBits  = UInt(sizeBitsWidth.W)
  val targetDir = UInt(dirWidth.W)
}

/** Thread-tagged store request from Execute to the core TX path. */
class NocWriteRequest(
    val threadWidth: Int,
    val addrWidth: Int = 32,
    val dataWidth: Int = 32
) extends Bundle {
  val threadId = UInt(threadWidth.W)
  val addr     = UInt(addrWidth.W)
  val data     = UInt(dataWidth.W)
}

/** Generic NoC flit types. The NoC transport treats these as opaque metadata. */
object NocFlitType {
  val Width  = 2
  val Data   = 0.U(Width.W)
  val Signal = 1.U(Width.W)
}

/** Protocol-agnostic message payload carried by the NoC transport. */
class NocMessagePayload(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val offsetWidth: Int = PortalConfig.PortalOffsetWidth,
    val dataWidth: Int = 32
) extends Bundle {
  val kind   = UInt(NocFlitType.Width.W)
  val id     = UInt(idWidth.W)
  val offset = UInt(offsetWidth.W)
  val data   = UInt(dataWidth.W)
}

/** TX message: sender-local transport direction plus an opaque payload. */
class NocTxMessage(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val offsetWidth: Int = PortalConfig.PortalOffsetWidth,
    val dataWidth: Int = 32,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Bundle {
  val targetDir = UInt(dirWidth.W)
  val payload   = new NocMessagePayload(idWidth, offsetWidth, dataWidth)
}

/** RX message: generic payload accompanied by a valid flag. */
class NocRxMessage(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val offsetWidth: Int = PortalConfig.PortalOffsetWidth,
    val dataWidth: Int = 32
) extends Bundle {
  val valid   = Bool()
  val payload = new NocMessagePayload(idWidth, offsetWidth, dataWidth)
}

/** Core-side TX intent before portal translation/signal alignment. */
class NocTxIntent(
    val threadWidth: Int,
    val addrWidth: Int = 32,
    val dataWidth: Int = 32,
    val idWidth: Int = PortalConfig.RallypointIdWidth,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Bundle {
  val threadId = UInt(threadWidth.W)
  val isSignal = Bool()

  val addr = UInt(addrWidth.W)
  val data = UInt(dataWidth.W)

  val targetDir    = UInt(dirWidth.W)
  val rallypointId = UInt(idWidth.W)
}

/** Thread-tagged generic TX command accepted by the forwarder. */
class NocTxCommand(
    val threadWidth: Int,
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val offsetWidth: Int = PortalConfig.PortalOffsetWidth,
    val dataWidth: Int = 32,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Bundle {
  val threadId = UInt(threadWidth.W)
  val message  = new NocTxMessage(idWidth, offsetWidth, dataWidth, dirWidth)
}

/** Lookup request from the TX preparation stage into PortalUnit. */
class PortalTxLookupReq(
    val addrWidth: Int = PortalConfig.AddrWidth
) extends Bundle {
  val addr = UInt(addrWidth.W)
}

/** One-cycle result of TX reverse portal lookup. */
class PortalTxLookupResp(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val offsetWidth: Int = PortalConfig.PortalOffsetWidth,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Bundle {
  val valid     = Bool()
  val hit       = Bool()
  val targetDir = UInt(dirWidth.W)
  val portalId  = UInt(idWidth.W)
  val offset    = UInt(offsetWidth.W)
}

/** Aligned signal event output from the RX dispatcher. */
class NocSignalEvent(
    val idWidth: Int = PortalConfig.RallypointIdWidth
) extends Bundle {
  val valid = Bool()
  val id    = UInt(idWidth.W)
}

package flexpret.core.noc

import chisel3._
import chisel3.util._
import flexpret.core.MMIOWriteIO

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

/**
  * Unified CSR-facing NoC control interface.
  * - portalCfg: Decoupled portal table configuration commands from CSR.
  * - write: Decoupled runtime store/write requests (MMIO-compatible payload).
  */
class NoCCoreCSRIO(
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val addrWidth: Int = PortalConfig.AddrWidth,
    val sizeBitsWidth: Int = PortalConfig.SizeBitsWidth,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Bundle {
  val portalCfg = Flipped(Decoupled(new PortalConfigCmd(idWidth, addrWidth, sizeBitsWidth, dirWidth)))
  val write     = Flipped(Decoupled(new MMIOWriteIO))
}

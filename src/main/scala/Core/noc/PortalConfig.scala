package flexpret.core.noc

import chisel3.util.log2Ceil

/**
  * Central portal / NoC configuration constants.
  *
  * Adjust these in one place when widening the NoC portal ID/offset fields or changing
  * the supported portal size range.
  */
object PortalConfig {
  val PortalIdWidth: Int       = 29
  val PortalOffsetWidth: Int   = 16
  val AddrWidth: Int           = 32

  val DirectionWidth: Int      = 3
  val RallypointIdWidth: Int   = 29
  val GridDimWidth: Int        = 16

  // Direction encoding: 0=N, 1=NE, 2=E, 3=SE, 4=S, 5=SW, 6=W, 7=NW.
  val DirNorth: Int            = 0
  val DirNorthEast: Int        = 1
  val DirEast: Int             = 2
  val DirSouthEast: Int        = 3
  val DirSouth: Int            = 4
  val DirSouthWest: Int        = 5
  val DirWest: Int             = 6
  val DirNorthWest: Int        = 7

  // Version / capability register (NOC_CAPA) layout.
  val NocVersion: Int          = 1
  val CapaPortals: Int         = 0
  val CapaSendDest: Int        = 1
  val CapaGrid: Int            = 2
  val NocCapabilities: Int     =
    (1 << CapaPortals) | (1 << CapaSendDest) | (1 << CapaGrid)

  // Supported per-portal power-of-two sizes: 2^MinPortalSizeBits .. 2^MaxPortalSizeBits.
  val MinPortalSizeBits: Int   = 2
  val MaxPortalSizeBits: Int   = PortalOffsetWidth
  val SizeBitsWidth: Int       = log2Ceil(MaxPortalSizeBits + 1)
  val NumSizeClasses: Int      = MaxPortalSizeBits - MinPortalSizeBits + 1

  // Reserved virtual address window for send portals (top-level 0x8000_0000 region).
  val SendPortalBaseAddr: Long  = 0x80000000L
  val SendPortalAddrBits: Int   = 24 // 16 MiB window; configurable
  val SendPortalWindowSize: Long = 1L << SendPortalAddrBits
  val SendPortalEndAddr: Long   = SendPortalBaseAddr + SendPortalWindowSize
}

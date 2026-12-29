package flexpret.core.noc

import chisel3.util.log2Ceil

/**
  * Central portal / NoC configuration constants.
  *
  * Adjust these in one place when widening the NoC portal ID/offset fields or changing
  * the supported portal size range.
  */
object PortalConfig {
  // Canonical portal ID carried on the NoC and used by receive lookups.
  val PortalIdWidth: Int       = 28
  val PortalOffsetWidth: Int   = 16
  val AddrWidth: Int           = 32

  // Sender portal words are {direction, canonical portal ID}.
  val DirectionWidth: Int      = 4
  val EncodedPortalIdWidth: Int = DirectionWidth + PortalIdWidth
  val RallypointIdWidth: Int   = PortalIdWidth
  val GridDimWidth: Int        = 16

  // Direction encoding: 0 reserved, 1=N, 2=NE, 3=E, 4=SE, 5=S, 6=SW, 7=W, 8=NW.
  val DirReserved: Int         = 0
  val DirNorth: Int            = 1
  val DirNorthEast: Int        = 2
  val DirEast: Int             = 3
  val DirSouthEast: Int        = 4
  val DirSouth: Int            = 5
  val DirSouthWest: Int        = 6
  val DirWest: Int             = 7
  val DirNorthWest: Int        = 8

  // Version / capability register (NOC_CAPA) layout.
  val NocVersion: Int          = 1
  val CapaPortals: Int         = 0
  val CapaSendDest: Int        = 1
  val CapaGrid: Int            = 2
  val CapaRallypoints: Int     = 3
  val NocCapabilities: Int     =
    (1 << CapaPortals) | (1 << CapaSendDest) | (1 << CapaGrid) | (1 << CapaRallypoints)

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

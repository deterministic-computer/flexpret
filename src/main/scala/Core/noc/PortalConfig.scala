package flexpret.core.noc

import chisel3.util.log2Ceil

/**
  * Central portal geometry constants.
  *
  * Adjust these in one place when widening the NoC portal ID/offset fields or changing
  * the supported portal size range. Proto-type offset width matches the 16-bit NoC field.
  */
object PortalConfig {
  val PortalIdWidth: Int       = 14
  val PortalOffsetWidth: Int   = 16
  val AddrWidth: Int           = 32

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

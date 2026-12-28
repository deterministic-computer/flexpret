package flexpret.core.noc

import chisel3._
import chisel3.util._

/** Value stored in the receive forward map: portalId -> base address. */
class ReceivePortalData(val addrWidth: Int) extends Bundle {
  val baseAddr = UInt(addrWidth.W)
}

/** Value stored in the send reverse map: aligned region -> {direction, portalId}. */
class ReversePortalData(val idWidth: Int, val dirWidth: Int) extends Bundle {
  val portalId  = UInt(idWidth.W)
  val targetDir = UInt(dirWidth.W)
}

/** RX forward lookup port: portalId -> baseAddr (one-cycle latency). */
class PortalLookupIO(val idWidth: Int = 14, val addrWidth: Int = 32) extends Bundle {
  val valid    = Input(Bool())
  val portalId = Input(UInt(idWidth.W))
  val validOut = Output(Bool())
  val hit      = Output(Bool())
  val baseAddr = Output(UInt(addrWidth.W))
}

/** TX reverse lookup port: targetAddr -> portalId, offset, baseAddr, direction (one-cycle latency). */
class PortalReverseLookupIO(
    val idWidth:       Int = 14,
    val addrWidth:     Int = 32,
    val sizeBitsWidth: Int = 5,
    val offsetWidth:   Int = 16,
    val dirWidth:      Int = PortalConfig.DirectionWidth
) extends Bundle {
  val valid      = Input(Bool())
  val targetAddr = Input(UInt(addrWidth.W))
  val validOut   = Output(Bool())
  val hit        = Output(Bool())
  val portalId   = Output(UInt(idWidth.W))
  val offset     = Output(UInt(offsetWidth.W))
  val baseAddr   = Output(UInt(addrWidth.W))
  val sizeBits   = Output(UInt(sizeBitsWidth.W))
  val targetDir  = Output(UInt(dirWidth.W))
}

/**
  * Portal lookup subsystem composed of reusable SetAssocLookupTable instances:
  *   - receive map:   portalId -> baseAddr                  (RX forward lookup)
  *   - send map:      (sizeBits, region) -> {dir, portalId} (TX reverse lookup)
  *
  * The sender-local direction is stored with the reverse-map portal lookup and
  * extracted after that single lookup. No destination lookup table is needed.
  *
  * This module is intentionally limited to portal storage, translation lookups, and
  * configuration coordination; NoC transport/pipeline logic stays in NoCCoreControl.
  */
class PortalLookupTables(
                           val numSets:            Int = 128,
                           val numWays:            Int = 4,
                           val idWidth:            Int = PortalConfig.PortalIdWidth,
                           val recvAddrWidth:      Int = 32,
                           val sendAddrWidth:      Int = PortalConfig.SendPortalAddrBits,
                           val numLookupPorts:     Int = 1, // number of RX forward lookup ports
                           val minPortalSizeBits:  Int = PortalConfig.MinPortalSizeBits,
                           val maxPortalSizeBits:  Int = PortalConfig.MaxPortalSizeBits,
                           val targetDirWidth:     Int = PortalConfig.DirectionWidth
                         ) extends Module {
  require(isPow2(numSets), "numSets must be a power of 2")
  require(numWays >= 1, "numWays must be at least 1")
  require(idWidth > log2Ceil(numSets), "idWidth must be wider than log2Ceil(numSets)")
  require(numLookupPorts > 0, "numLookupPorts must be at least 1")
  require(minPortalSizeBits >= 0, "minPortalSizeBits must be non-negative")
  require(maxPortalSizeBits >= minPortalSizeBits, "maxPortalSizeBits must be >= minPortalSizeBits")
  require(maxPortalSizeBits <= PortalConfig.MaxPortalSizeBits,
    s"maxPortalSizeBits must be <= PortalConfig.MaxPortalSizeBits (${PortalConfig.MaxPortalSizeBits})")
  require(maxPortalSizeBits <= recvAddrWidth, "maxPortalSizeBits must not exceed recvAddrWidth")
  require(maxPortalSizeBits <= sendAddrWidth, "maxPortalSizeBits must not exceed sendAddrWidth")

  val sizeBitsWidth  = PortalConfig.SizeBitsWidth
  val numSizeClasses = maxPortalSizeBits - minPortalSizeBits + 1

  val io = IO(new Bundle {
    val cfg          = Flipped(Decoupled(new PortalConfigCmd(idWidth, PortalConfig.AddrWidth, sizeBitsWidth, targetDirWidth)))
    val rxLookup     = Vec(numLookupPorts, new PortalLookupIO(idWidth, recvAddrWidth))
    val txLookup     = new PortalReverseLookupIO(
      idWidth,
      sendAddrWidth,
      sizeBitsWidth,
      PortalConfig.PortalOffsetWidth,
      targetDirWidth
    )
    val bucketFull   = Output(Bool())
  })

  // Reverse key is (sizeBits, regionIndex), where regionIndex = sendAddr >> sizeBits.
  val reverseKeyWidth = sizeBitsWidth + sendAddrWidth

  def makeReverseKey(addr: UInt, sizeBits: UInt): UInt = {
    val region = (addr >> sizeBits).pad(sendAddrWidth)
    Cat(sizeBits, region)
  }

  // ==========================================================================
  // Two reusable lookup tables
  // ==========================================================================
  val receiveTable = Module(new SetAssocLookupTable(
    gen             = new ReceivePortalData(recvAddrWidth),
    numSets         = numSets,
    numWays         = numWays,
    keyWidth        = idWidth,
    numLookupPorts  = numLookupPorts
  ))

  val reverseTable = Module(new SetAssocLookupTable(
    gen             = new ReversePortalData(idWidth, targetDirWidth),
    numSets         = numSets,
    numWays         = numWays,
    keyWidth        = reverseKeyWidth,
    numLookupPorts  = numSizeClasses
  ))

  // ==========================================================================
  // Configuration coordinator
  // ==========================================================================
  val sIdle :: sRecvCfg :: sSendRev :: Nil = Enum(3)
  val cfgState = RegInit(sIdle)
  val cmdReg   = Reg(new PortalConfigCmd(idWidth, PortalConfig.AddrWidth, sizeBitsWidth, targetDirWidth))

  io.cfg.ready := cfgState === sIdle
  io.bucketFull :=
    receiveTable.io.cfg.bucketFull ||
    reverseTable.io.cfg.bucketFull

  // Default sub-table config connections.
  receiveTable.io.cfg.valid      := false.B
  receiveTable.io.cfg.invalidate := false.B
  receiveTable.io.cfg.key        := cmdReg.portalId
  receiveTable.io.cfg.value.baseAddr := cmdReg.baseAddr(recvAddrWidth - 1, 0)

  reverseTable.io.cfg.valid      := false.B
  reverseTable.io.cfg.invalidate := false.B
  reverseTable.io.cfg.key        := makeReverseKey(cmdReg.baseAddr(sendAddrWidth - 1, 0), cmdReg.sizeBits)
  reverseTable.io.cfg.value.portalId  := cmdReg.portalId
  reverseTable.io.cfg.value.targetDir := cmdReg.targetDir

  when(cfgState === sIdle && io.cfg.valid) {
    cmdReg := io.cfg.bits
    cfgState := Mux(io.cfg.bits.isSend, sSendRev, sRecvCfg)
  }

  when(cfgState === sRecvCfg) {
    receiveTable.io.cfg.valid      := true.B
    receiveTable.io.cfg.invalidate := cmdReg.invalidate
    when(receiveTable.io.cfg.ready) { cfgState := sIdle }
  }.elsewhen(cfgState === sSendRev) {
    reverseTable.io.cfg.valid      := true.B
    reverseTable.io.cfg.invalidate := cmdReg.invalidate
    when(reverseTable.io.cfg.ready) { cfgState := sIdle }
  }

  // ==========================================================================
  // RX forward lookup connections
  // ==========================================================================
  for (p <- 0 until numLookupPorts) {
    receiveTable.io.lookup(p).valid := io.rxLookup(p).valid
    receiveTable.io.lookup(p).key   := io.rxLookup(p).portalId
    io.rxLookup(p).validOut := receiveTable.io.lookup(p).validOut
    io.rxLookup(p).hit      := receiveTable.io.lookup(p).hit
    io.rxLookup(p).baseAddr := receiveTable.io.lookup(p).value.baseAddr
  }

  // ==========================================================================
  // TX reverse lookup connections (all size classes queried in parallel)
  // ==========================================================================
  for (p <- 0 until numSizeClasses) {
    val k = minPortalSizeBits + p
    reverseTable.io.lookup(p).valid := io.txLookup.valid
    reverseTable.io.lookup(p).key   := makeReverseKey(io.txLookup.targetAddr, k.U(sizeBitsWidth.W))
  }

  val s1_txValid = RegNext(io.txLookup.valid, false.B)
  val s1_txAddr  = RegEnable(io.txLookup.targetAddr, io.txLookup.valid)

  val maxAddrValue = (BigInt(1) << sendAddrWidth) - 1
  val classResults = (0 until numSizeClasses).map { p =>
    val k = minPortalSizeBits + p
    val classHit = reverseTable.io.lookup(p).hit
    val portalId = reverseTable.io.lookup(p).value.portalId
    val targetDir = reverseTable.io.lookup(p).value.targetDir

    val offsetMask = ((BigInt(1) << k) - 1).U(sendAddrWidth.W)
    val baseMask   = (maxAddrValue ^ ((BigInt(1) << k) - 1)).U(sendAddrWidth.W)
    val offsetRaw  = s1_txAddr & offsetMask
    val offsetOut =
      if (sendAddrWidth >= PortalConfig.PortalOffsetWidth) offsetRaw(PortalConfig.PortalOffsetWidth - 1, 0)
      else offsetRaw.pad(PortalConfig.PortalOffsetWidth)

    (classHit, portalId, targetDir, offsetOut, s1_txAddr & baseMask, k.U(sizeBitsWidth.W))
  }

  val classHits      = classResults.map(_._1)
  val classPortalIds = classResults.map(_._2)
  val classDirs      = classResults.map(_._3)
  val classOffsets   = classResults.map(_._4)
  val classBaseAddrs = classResults.map(_._5)
  val classSizeBits  = classResults.map(_._6)
  val txAnyHit       = VecInit(classHits).asUInt.orR

  io.txLookup.validOut := s1_txValid
  io.txLookup.hit      := s1_txValid && txAnyHit
  io.txLookup.portalId := Mux1H(classHits, classPortalIds)
  io.txLookup.targetDir := Mux1H(classHits, classDirs)
  io.txLookup.offset   := Mux1H(classHits, classOffsets)
  io.txLookup.baseAddr := Mux1H(classHits, classBaseAddrs)
  io.txLookup.sizeBits := Mux1H(classHits, classSizeBits)
}

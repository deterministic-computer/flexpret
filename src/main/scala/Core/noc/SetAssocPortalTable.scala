package flexpret.core.noc

import chisel3._
import chisel3.util._

/** Stored forward-table entry: portalId hash tag plus portal translation info. */
class HashPortalData(
    val tagWidth:      Int,
    val addrWidth:     Int,
    val sizeBitsWidth: Int,
    val revSetWidth:   Int,
    val revWayWidth:   Int
) extends Bundle {
  val tag      = UInt(tagWidth.W)
  val baseAddr = UInt(addrWidth.W)
  val sizeBits = UInt(sizeBitsWidth.W)
  // Location of this portal's reverse-map entry, used to clear it on invalidate/replace.
  val revSet   = UInt(revSetWidth.W)
  val revWay   = UInt(revWayWidth.W)
}

/** Stored reverse-table entry: hashed (sizeBits, regionIndex) tag plus portalId. */
class ReversePortalData(val tagWidth: Int, val idWidth: Int) extends Bundle {
  val tag      = UInt(tagWidth.W)
  val portalId = UInt(idWidth.W)
}

/** RX forward lookup port: portalId -> baseAddr (one-cycle latency). */
class PortalLookupIO(val idWidth: Int = 14, val addrWidth: Int = 32) extends Bundle {
  val valid    = Input(Bool())
  val portalId = Input(UInt(idWidth.W))
  val validOut = Output(Bool())
  val hit      = Output(Bool())
  val baseAddr = Output(UInt(addrWidth.W))
}

/** TX reverse lookup port: targetAddr -> portalId, offset, baseAddr (one-cycle latency). */
class PortalReverseLookupIO(
    val idWidth:        Int = 14,
    val addrWidth:      Int = 32,
    val sizeBitsWidth:  Int = 5,
    val offsetWidth:    Int = 16
) extends Bundle {
  val valid     = Input(Bool())
  val targetAddr = Input(UInt(addrWidth.W))
  val validOut  = Output(Bool())
  val hit       = Output(Bool())
  val portalId  = Output(UInt(idWidth.W))
  val offset    = Output(UInt(offsetWidth.W))
  val baseAddr  = Output(UInt(addrWidth.W))
  val sizeBits  = Output(UInt(sizeBitsWidth.W))
}

/**
  * Set-associative portal translation table with:
  *   - multiple RX forward lookup ports (hashed by portalId),
  *   - one TX reverse lookup port (hashed by (sizeBits, aligned region index)).
  *
  * Portals are power-of-two sized and aligned to their size; the compiler guarantees they
  * do not overlap, so at most one size class can match a TX target address.
  */
class SetAssocPortalTable(
                           val numSets:         Int = 128, // 128 sets x 4 ways = 512 entries
                           val numWays:         Int = 4,
                           val idWidth:         Int = PortalConfig.PortalIdWidth,
                           val addrWidth:       Int = 32,
                           val numLookupPorts:  Int = 1,   // number of RX forward lookup ports
                           val minPortalSizeBits: Int = PortalConfig.MinPortalSizeBits,
                           val maxPortalSizeBits: Int = PortalConfig.MaxPortalSizeBits
                         ) extends Module {
  require(isPow2(numSets), "numSets must be a power of 2")
  require(numWays >= 1, "numWays must be at least 1")
  require(idWidth > log2Ceil(numSets), "idWidth must be wider than log2Ceil(numSets)")
  require(numLookupPorts > 0, "numLookupPorts must be at least 1")
  require(minPortalSizeBits >= 0, "minPortalSizeBits must be non-negative")
  require(maxPortalSizeBits >= minPortalSizeBits, "maxPortalSizeBits must be >= minPortalSizeBits")
  require(maxPortalSizeBits <= PortalConfig.MaxPortalSizeBits,
    s"maxPortalSizeBits must be <= PortalConfig.MaxPortalSizeBits (${PortalConfig.MaxPortalSizeBits})")
  require(maxPortalSizeBits <= addrWidth, "maxPortalSizeBits must not exceed addrWidth")

  val idxWidth       = log2Ceil(numSets)
  val tagWidth       = idWidth - idxWidth
  val wayIdxWidth    = math.max(1, log2Ceil(numWays))
  val sizeBitsWidth  = PortalConfig.SizeBitsWidth
  val numSizeClasses = maxPortalSizeBits - minPortalSizeBits + 1

  val io = IO(new Bundle {
    val cfg        = new PortalCfgIO(idWidth, addrWidth)
    val rxLookup   = Vec(numLookupPorts, new PortalLookupIO(idWidth, addrWidth))
    val txLookup   = new PortalReverseLookupIO(
      idWidth,
      addrWidth,
      sizeBitsWidth,
      PortalConfig.PortalOffsetWidth
    )
  })

  // General XOR-fold hash over a key of arbitrary width.
  def hashIndex(key: UInt, keyWidth: Int, idxW: Int): UInt = {
    val chunks = (0 until keyWidth by idxW).map { lsb =>
      val msb = math.min(lsb + idxW - 1, keyWidth - 1)
      key(msb, lsb).pad(idxW)
    }
    chunks.reduce(_ ^ _)
  }

  def hashTag(key: UInt, keyWidth: Int, idxW: Int): UInt = key(keyWidth - 1, idxW)

  // Forward key is the portalId itself.
  def getIndex(id: UInt): UInt = hashIndex(id, idWidth, idxWidth)
  def getTag(id: UInt): UInt   = hashTag(id, idWidth, idxWidth)

  // Reverse key is (sizeBits, regionIndex), where regionIndex = addr >> sizeBits.
  val reverseKeyWidth = sizeBitsWidth + addrWidth
  require(reverseKeyWidth > idxWidth, "reverse key width must be wider than set index width")

  def makeReverseKey(addr: UInt, sizeBits: UInt): UInt = {
    val region = (addr >> sizeBits).pad(addrWidth)
    Cat(sizeBits, region)
  }

  // Valid bits in flip-flops so reset clears all entries and all ports can read in parallel.
  val validArray = RegInit(VecInit(Seq.fill(numWays)(VecInit(Seq.fill(numSets)(false.B)))))
  val revValidArray = RegInit(VecInit(Seq.fill(numWays)(VecInit(Seq.fill(numSets)(false.B)))))

  // Forward map: one multi-read memory per way, with one read port per RX lookup + config.
  val configReadPort = numLookupPorts
  val ways = Seq.tabulate(numWays) { _ =>
    Module(new MultiReadSyncMem(
      gen          = new HashPortalData(tagWidth, addrWidth, sizeBitsWidth, idxWidth, wayIdxWidth),
      depth        = numSets,
      numReadPorts = numLookupPorts + 1
    ))
  }

  // Reverse map: one read port per supported size class (parallel class lookup) + config.
  val revConfigReadPort = numSizeClasses
  val revWays = Seq.tabulate(numWays) { _ =>
    Module(new MultiReadSyncMem(
      gen          = new ReversePortalData(reverseKeyWidth - idxWidth, idWidth),
      depth        = numSets,
      numReadPorts = numSizeClasses + 1
    ))
  }

  // ==========================================================================
  // 1. Lookup Key Generation & Configuration FSM
  // ==========================================================================
  val lkpIdx = VecInit((0 until numLookupPorts).map(p => getIndex(io.rxLookup(p).portalId)))
  val lkpTag = VecInit((0 until numLookupPorts).map(p => getTag(io.rxLookup(p).portalId)))

  val txClassIdx = VecInit((0 until numSizeClasses).map { p =>
    val key = makeReverseKey(
      io.txLookup.targetAddr,
      (minPortalSizeBits + p).U(sizeBitsWidth.W)
    )
    hashIndex(key, reverseKeyWidth, idxWidth)
  })

  val cfgIdx    = getIndex(io.cfg.portalId)
  val cfgRevKey = makeReverseKey(io.cfg.baseAddr, io.cfg.sizeBits)
  val cfgRevIdx = hashIndex(cfgRevKey, reverseKeyWidth, idxWidth)
  val cfgRevTag = hashTag(cfgRevKey, reverseKeyWidth, idxWidth)

  val sIdle :: sCommit :: Nil = Enum(2)
  val state          = RegInit(sIdle)
  val cfgInvReg      = Reg(Bool())
  val cfgIdReg       = Reg(UInt(idWidth.W))
  val cfgIdxReg      = Reg(UInt(idxWidth.W))
  val cfgTagReg      = Reg(UInt(tagWidth.W))
  val cfgAddrReg     = Reg(UInt(addrWidth.W))
  val cfgSizeBitsReg = Reg(UInt(sizeBitsWidth.W))
  val cfgRevIdxReg   = Reg(UInt(idxWidth.W))
  val cfgRevTagReg   = Reg(UInt((reverseKeyWidth - idxWidth).W))

  // Config reads use dedicated logical read ports, so they never contend with lookups.
  val cfgCanStart = state === sIdle
  io.cfg.ready      := cfgCanStart
  io.cfg.bucketFull := false.B

  val cfgWriteData = Wire(new HashPortalData(tagWidth, addrWidth, sizeBitsWidth, idxWidth, wayIdxWidth))
  cfgWriteData.tag      := 0.U
  cfgWriteData.baseAddr := 0.U
  cfgWriteData.sizeBits := 0.U
  cfgWriteData.revSet   := 0.U
  cfgWriteData.revWay   := 0.U

  val cfgRevWriteData = Wire(new ReversePortalData(reverseKeyWidth - idxWidth, idWidth))
  cfgRevWriteData.tag      := 0.U
  cfgRevWriteData.portalId := 0.U

  // Default memory connections.
  for (w <- 0 until numWays) {
    val way = ways(w)
    for (p <- 0 until numLookupPorts) {
      way.io.read(p).addr   := lkpIdx(p)
      way.io.read(p).enable := io.rxLookup(p).valid
    }
    way.io.read(configReadPort).addr   := cfgIdx
    way.io.read(configReadPort).enable := cfgCanStart && io.cfg.valid

    way.io.write.enable := false.B
    way.io.write.addr   := cfgIdx
    way.io.write.data   := cfgWriteData

    val revWay = revWays(w)
    for (p <- 0 until numSizeClasses) {
      revWay.io.read(p).addr   := txClassIdx(p)
      revWay.io.read(p).enable := io.txLookup.valid
    }
    revWay.io.read(revConfigReadPort).addr   := cfgRevIdx
    revWay.io.read(revConfigReadPort).enable := cfgCanStart && io.cfg.valid

    revWay.io.write.enable := false.B
    revWay.io.write.addr   := cfgRevIdx
    revWay.io.write.data   := cfgRevWriteData
  }

  when(cfgCanStart && io.cfg.valid) {
    cfgInvReg      := io.cfg.invalidate
    cfgIdReg       := io.cfg.portalId
    cfgIdxReg      := cfgIdx
    cfgTagReg      := getTag(io.cfg.portalId)
    cfgAddrReg     := io.cfg.baseAddr
    cfgSizeBitsReg := io.cfg.sizeBits
    cfgRevIdxReg   := cfgRevIdx
    cfgRevTagReg   := cfgRevTag
    state          := sCommit
  }.elsewhen(state === sCommit) {
    // Forward table lookup results (from previous idle read cycle).
    val cfgWayReads = (0 until numWays).map(w => ways(w).io.read(configReadPort).data)
    val existingMatches = VecInit((0 until numWays).map(w =>
      validArray(w)(cfgIdxReg) && (cfgWayReads(w).tag === cfgTagReg)
    ))
    val fwdExists      = existingMatches.asUInt.orR
    val fwdExistingWay = OHToUInt(existingMatches).pad(wayIdxWidth)
    val existingData   = Mux1H(existingMatches, cfgWayReads)

    val fwdFreeWays  = VecInit((0 until numWays).map(w => !validArray(w)(cfgIdxReg)))
    val fwdHasFree   = fwdFreeWays.asUInt.orR
    val fwdFirstFree = PriorityEncoder(fwdFreeWays).pad(wayIdxWidth)
    val fwdTargetWay = Mux(fwdExists, fwdExistingWay, fwdFirstFree)

    // Reverse table lookup results for the new portal's (sizeBits, region) key.
    val revWayReads = (0 until numWays).map(w => revWays(w).io.read(revConfigReadPort).data)
    val revExistingMatches = VecInit((0 until numWays).map(w =>
      revValidArray(w)(cfgRevIdxReg) && (revWayReads(w).tag === cfgRevTagReg)
    ))
    val revExists      = revExistingMatches.asUInt.orR
    val revExistingWay = OHToUInt(revExistingMatches).pad(wayIdxWidth)

    // If replacing an existing portal, its old reverse slot can be reused in this cycle.
    val revFreeWays = VecInit((0 until numWays).map(w =>
      !revValidArray(w)(cfgRevIdxReg) ||
      (fwdExists && (existingData.revSet === cfgRevIdxReg) && (existingData.revWay === w.U))
    ))
    val revHasFree   = revFreeWays.asUInt.orR
    val revFirstFree = PriorityEncoder(revFreeWays).pad(wayIdxWidth)
    val revTargetWay = Mux(revExists, revExistingWay, revFirstFree)

    when(cfgInvReg) {
      when(fwdExists) {
        validArray(fwdExistingWay)(cfgIdxReg) := false.B
        revValidArray(existingData.revWay)(existingData.revSet) := false.B
      }
    }.otherwise {
      val canWrite = (fwdExists || fwdHasFree) && (revExists || revHasFree)
      when(canWrite) {
        val oldRevLocDiffers =
          fwdExists &&
          ((existingData.revSet =/= cfgRevIdxReg) || (existingData.revWay =/= revTargetWay))

        cfgWriteData.tag      := cfgTagReg
        cfgWriteData.baseAddr := cfgAddrReg
        cfgWriteData.sizeBits := cfgSizeBitsReg
        cfgWriteData.revSet   := cfgRevIdxReg
        cfgWriteData.revWay   := revTargetWay

        cfgRevWriteData.tag      := cfgRevTagReg
        cfgRevWriteData.portalId := cfgIdReg

        // Clear an old reverse slot only if the portal moved to a different slot.
        when(oldRevLocDiffers) {
          revValidArray(existingData.revWay)(existingData.revSet) := false.B
        }

        validArray(fwdTargetWay)(cfgIdxReg) := true.B
        for (w <- 0 until numWays) {
          when(fwdTargetWay === w.U) {
            ways(w).io.write.enable := true.B
            ways(w).io.write.addr   := cfgIdxReg
            ways(w).io.write.data   := cfgWriteData
          }
        }

        revValidArray(revTargetWay)(cfgRevIdxReg) := true.B
        for (w <- 0 until numWays) {
          when(revTargetWay === w.U) {
            revWays(w).io.write.enable := true.B
            revWays(w).io.write.addr   := cfgRevIdxReg
            revWays(w).io.write.data   := cfgRevWriteData
          }
        }
      }.otherwise {
        io.cfg.bucketFull := true.B
      }
    }
    state := sIdle
  }

  // ==========================================================================
  // 2. Per-Port RX Forward Lookup Resolution (1 Cycle After rxLookup.valid)
  // ==========================================================================
  for (p <- 0 until numLookupPorts) {
    val s1_valid = RegNext(io.rxLookup(p).valid, false.B)
    val s1_idx   = RegEnable(lkpIdx(p), io.rxLookup(p).valid)
    val s1_tag   = RegEnable(lkpTag(p), io.rxLookup(p).valid)

    val wayReads = (0 until numWays).map(w => ways(w).io.read(p).data)
    val wayMatches = (0 until numWays).map(w =>
      validArray(w)(s1_idx) && (wayReads(w).tag === s1_tag)
    )
    val matchedData = Mux1H(wayMatches, wayReads)

    io.rxLookup(p).validOut := s1_valid
    io.rxLookup(p).hit      := s1_valid && VecInit(wayMatches).asUInt.orR
    io.rxLookup(p).baseAddr := matchedData.baseAddr
  }

  // ==========================================================================
  // 3. TX Reverse Lookup Resolution (1 Cycle After txLookup.valid)
  // ==========================================================================
  val s1_txValid = RegNext(io.txLookup.valid, false.B)
  val s1_txAddr  = RegEnable(io.txLookup.targetAddr, io.txLookup.valid)

  val maxAddrValue = (BigInt(1) << addrWidth) - 1
  val classResults = (0 until numSizeClasses).map { p =>
    val k = minPortalSizeBits + p
    val s1Key = makeReverseKey(s1_txAddr, k.U(sizeBitsWidth.W))
    val s1Idx = hashIndex(s1Key, reverseKeyWidth, idxWidth)
    val s1Tag = hashTag(s1Key, reverseKeyWidth, idxWidth)

    val revWayReads = (0 until numWays).map(w => revWays(w).io.read(p).data)
    val matches = (0 until numWays).map(w =>
      revValidArray(w)(s1Idx) && (revWayReads(w).tag === s1Tag)
    )
    val classHit  = VecInit(matches).asUInt.orR
    val classData = Mux1H(matches, revWayReads)

    val offsetMask = ((BigInt(1) << k) - 1).U(addrWidth.W)
    val baseMask   = (maxAddrValue ^ ((BigInt(1) << k) - 1)).U(addrWidth.W)
    val offsetRaw  = s1_txAddr & offsetMask
    val offsetOut =
      if (addrWidth >= PortalConfig.PortalOffsetWidth) offsetRaw(PortalConfig.PortalOffsetWidth - 1, 0)
      else offsetRaw.pad(PortalConfig.PortalOffsetWidth)

    (classHit, classData.portalId, offsetOut, s1_txAddr & baseMask, k.U(sizeBitsWidth.W))
  }

  val classHits      = classResults.map(_._1)
  val classPortalIds = classResults.map(_._2)
  val classOffsets   = classResults.map(_._3)
  val classBaseAddrs = classResults.map(_._4)
  val classSizeBits  = classResults.map(_._5)
  val txAnyHit       = VecInit(classHits).asUInt.orR

  io.txLookup.validOut := s1_txValid
  io.txLookup.hit      := s1_txValid && txAnyHit
  io.txLookup.portalId := Mux1H(classHits, classPortalIds)
  io.txLookup.offset   := Mux1H(classHits, classOffsets)
  io.txLookup.baseAddr := Mux1H(classHits, classBaseAddrs)
  io.txLookup.sizeBits := Mux1H(classHits, classSizeBits)
}

package flexpret.core.noc

import chisel3._
import chisel3.util._

class HashPortalData(val tagWidth: Int, val addrWidth: Int) extends Bundle {
  val tag      = UInt(tagWidth.W)
  val baseAddr = UInt(addrWidth.W)
}

class PortalCfgIO(val idWidth: Int = 14, val addrWidth: Int = 32) extends Bundle {
  val valid      = Input(Bool())
  val ready      = Output(Bool())
  val invalidate = Input(Bool())
  val portalId   = Input(UInt(idWidth.W))
  val baseAddr   = Input(UInt(addrWidth.W))
  val bucketFull = Output(Bool())
}

class SetAssocPortalTable(
                           val numSets:   Int = 128, // 128 sets x 4 ways = 512 entries (2.5 KB BRAM)
                           val numWays:   Int = 4,
                           val idWidth:   Int = 14,
                           val addrWidth: Int = 32
                         ) extends Module {
  require(isPow2(numSets), "numSets must be a power of 2")
  require(idWidth > log2Ceil(numSets), "idWidth must be wider than log2Ceil(numSets)")

  val idxWidth = log2Ceil(numSets) // 7 bits for 128 sets
  val tagWidth = idWidth - idxWidth // 7 bits for 14-bit portalId

  val io = IO(new Bundle {
    val cfg = new PortalCfgIO(idWidth, addrWidth)

    val lookup = new Bundle {
      val valid     = Input(Bool())
      val portalId  = Input(UInt(idWidth.W))
      val offset    = Input(UInt(addrWidth.W))
      val validOut  = Output(Bool())
      val hit       = Output(Bool())
      val finalAddr = Output(UInt(addrWidth.W))
    }
  })

  // XOR-fold portalId across idxWidth-sized chunks so all ID bits affect set selection
  def getIndex(id: UInt): UInt = {
    val chunks = (0 until idWidth by idxWidth).map { lsb =>
      val msb = math.min(lsb + idxWidth - 1, idWidth - 1)
      id(msb, lsb).pad(idxWidth)
    }
    chunks.reduce(_ ^ _)
  }

  def getTag(id: UInt): UInt = id(idWidth - 1, idxWidth)

  // Valid bits in flip-flops (512 FFs) so hardware reset clears all entries immediately
  val validArray = RegInit(VecInit(Seq.fill(numWays)(VecInit(Seq.fill(numSets)(false.B)))))

  // 4 parallel Simple Dual-Port BRAM banks storing (tag, baseAddr)
  val ways = Seq.fill(numWays)(SyncReadMem(numSets, new HashPortalData(tagWidth, addrWidth)))

  // ==========================================================================
  // 1. Shared Read Port & Configuration FSM Control
  // ==========================================================================
  val sIdle :: sCommit :: Nil = Enum(2)
  val state      = RegInit(sIdle)
  val cfgInvReg  = Reg(Bool())
  val cfgIdxReg  = Reg(UInt(idxWidth.W))
  val cfgTagReg  = Reg(UInt(tagWidth.W))
  val cfgAddrReg = Reg(UInt(addrWidth.W))

  // Data-path lookups get priority over config reads to keep BRAMs strictly 1R1W
  val cfgCanStart = (state === sIdle) && !io.lookup.valid
  io.cfg.ready   := cfgCanStart
  io.cfg.bucketFull := false.B

  val lkpIdx = getIndex(io.lookup.portalId)
  val cfgIdx = getIndex(io.cfg.portalId)

  val rdAddr   = Mux(io.lookup.valid, lkpIdx, cfgIdx)
  val rdEn     = io.lookup.valid || (cfgCanStart && io.cfg.valid)
  val wayReads = ways.map(_.read(rdAddr, rdEn))

  // Read-during-write forwarding registers (if cfg writes same set lookup reads)
  val s1_fwdValid = RegInit(false.B)
  val s1_fwdWay   = Reg(UInt(log2Ceil(numWays).W))
  val s1_fwdData  = Reg(new HashPortalData(tagWidth, addrWidth))
  s1_fwdValid := false.B

  when(cfgCanStart && io.cfg.valid) {
    cfgInvReg  := io.cfg.invalidate
    cfgIdxReg  := cfgIdx
    cfgTagReg  := getTag(io.cfg.portalId)
    cfgAddrReg := io.cfg.baseAddr
    state      := sCommit
  }.elsewhen(state === sCommit) {
    val existingMatches = VecInit((0 until numWays).map(w =>
      validArray(w)(cfgIdxReg) && (wayReads(w).tag === cfgTagReg)
    ))
    val exists       = existingMatches.asUInt.orR
    val existingWay  = OHToUInt(existingMatches)

    val freeWays     = VecInit((0 until numWays).map(w => !validArray(w)(cfgIdxReg)))
    val hasFreeWay   = freeWays.asUInt.orR
    val firstFreeWay = PriorityEncoder(freeWays)

    when(cfgInvReg) {
      when(exists) {
        validArray(existingWay)(cfgIdxReg) := false.B
      }
    }.otherwise {
      val targetWay = Mux(exists, existingWay, firstFreeWay)
      when(exists || hasFreeWay) {
        val writeData = Wire(new HashPortalData(tagWidth, addrWidth))
        writeData.tag      := cfgTagReg
        writeData.baseAddr := cfgAddrReg

        validArray(targetWay)(cfgIdxReg) := true.B
        for (w <- 0 until numWays) {
          when(targetWay === w.U) {
            ways(w).write(cfgIdxReg, writeData)
          }
        }

        // Forward new data if a lookup is reading this exact set on the same cycle
        when(io.lookup.valid && (lkpIdx === cfgIdxReg)) {
          s1_fwdValid := true.B
          s1_fwdWay   := targetWay
          s1_fwdData  := writeData
        }
      }.otherwise {
        io.cfg.bucketFull := true.B
      }
    }
    state := sIdle
  }

  // ==========================================================================
  // 2. Stage 1 Lookup Resolution (1 Cycle After io.lookup.valid)
  // ==========================================================================
  val s1_valid  = RegNext(io.lookup.valid, false.B)
  val s1_idx    = RegEnable(lkpIdx, io.lookup.valid)
  val s1_tag    = RegEnable(getTag(io.lookup.portalId), io.lookup.valid)
  val s1_offset = RegEnable(io.lookup.offset, io.lookup.valid)

  val effectiveWays = (0 until numWays).map { w =>
    Mux(s1_fwdValid && (s1_fwdWay === w.U), s1_fwdData, wayReads(w))
  }

  val wayMatches = (0 until numWays).map { w =>
    validArray(w)(s1_idx) && (effectiveWays(w).tag === s1_tag)
  }

  val matchedData = Mux1H(wayMatches, effectiveWays)

  io.lookup.validOut  := s1_valid
  io.lookup.hit       := s1_valid && VecInit(wayMatches).asUInt.orR
  io.lookup.finalAddr := matchedData.baseAddr + s1_offset
}
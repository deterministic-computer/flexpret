package flexpret.core.noc

import chisel3._
import chisel3.util._

/** One synchronous lookup port for a generic tagged table. */
class GenericLookupPort[V <: Data](val keyWidth: Int, gen: V) extends Bundle {
  val valid    = Input(Bool())
  val key      = Input(UInt(keyWidth.W))
  val validOut = Output(Bool())
  val hit      = Output(Bool())
  val value    = Output(gen.cloneType)
}

/** Configuration/update interface for a generic tagged table. */
class GenericLookupCfgIO[V <: Data](val keyWidth: Int, gen: V) extends Bundle {
  val valid      = Input(Bool())
  val ready      = Output(Bool())
  val invalidate = Input(Bool())
  val key        = Input(UInt(keyWidth.W))
  val value      = Input(gen.cloneType)
  val bucketFull = Output(Bool())
}

/** Stored table entry: hashed key tag plus user value. */
class LookupEntry[V <: Data](val tagWidth: Int, gen: V) extends Bundle {
  val tag   = UInt(tagWidth.W)
  val value = gen.cloneType
}

/**
  * Reusable set-associative lookup table:
  *   - keyWidth-bit keys hashed into numSets x numWays entries,
  *   - arbitrary value bundle V,
  *   - numLookupPorts independent one-cycle lookup ports,
  *   - read-modify-write configuration port with replace/invalidate support.
  *
  * Physical read-port replication is hidden inside MultiReadSyncMem.
  */
class SetAssocLookupTable[V <: Data](
    gen: V,
    val numSets: Int,
    val numWays: Int,
    val keyWidth: Int,
    val numLookupPorts: Int = 1
) extends Module {
  require(isPow2(numSets), "numSets must be a power of 2")
  require(numWays >= 1, "numWays must be at least 1")
  require(keyWidth > log2Ceil(numSets), "keyWidth must be wider than log2Ceil(numSets)")
  require(numLookupPorts >= 1, "numLookupPorts must be at least 1")

  val idxWidth     = log2Ceil(numSets)
  val tagWidth     = keyWidth - idxWidth
  val wayIdxWidth  = math.max(1, log2Ceil(numWays))

  val io = IO(new Bundle {
    val lookup = Vec(numLookupPorts, new GenericLookupPort(keyWidth, gen))
    val cfg    = new GenericLookupCfgIO(keyWidth, gen)
  })

  // XOR-fold key across idxWidth-sized chunks so all key bits affect set selection.
  private def hashIndex(key: UInt): UInt = {
    val chunks = (0 until keyWidth by idxWidth).map { lsb =>
      val msb = math.min(lsb + idxWidth - 1, keyWidth - 1)
      key(msb, lsb).pad(idxWidth)
    }
    chunks.reduce(_ ^ _)
  }

  private def hashTag(key: UInt): UInt = key(keyWidth - 1, idxWidth)

  val validArray = RegInit(VecInit(Seq.fill(numWays)(VecInit(Seq.fill(numSets)(false.B)))))

  // Config read port is the last logical port; everything is hidden in the abstraction.
  val configReadPort = numLookupPorts
  val ways = Seq.tabulate(numWays) { _ =>
    Module(new MultiReadSyncMem(
      gen          = new LookupEntry(tagWidth, gen),
      depth        = numSets,
      numReadPorts = numLookupPorts + 1
    ))
  }

  // ==========================================================================
  // Lookup ports
  // ==========================================================================
  val lkpIdx = VecInit((0 until numLookupPorts).map(p => hashIndex(io.lookup(p).key)))
  val lkpTag = VecInit((0 until numLookupPorts).map(p => hashTag(io.lookup(p).key)))

  for (p <- 0 until numLookupPorts) {
    for (w <- 0 until numWays) {
      ways(w).io.read(p).addr   := lkpIdx(p)
      ways(w).io.read(p).enable := io.lookup(p).valid
    }
  }

  // ==========================================================================
  // Configuration FSM
  // ==========================================================================
  val sIdle :: sCommit :: Nil = Enum(2)
  val state      = RegInit(sIdle)
  val cfgInvReg  = Reg(Bool())
  val cfgIdxReg  = Reg(UInt(idxWidth.W))
  val cfgTagReg  = Reg(UInt(tagWidth.W))
  val cfgValReg  = Reg(gen.cloneType)

  val cfgCanStart = state === sIdle
  io.cfg.ready      := cfgCanStart
  io.cfg.bucketFull := false.B

  val cfgIdx = hashIndex(io.cfg.key)
  val cfgTag = hashTag(io.cfg.key)

  val cfgWriteData = Wire(new LookupEntry(tagWidth, gen))
  cfgWriteData.tag   := 0.U
  cfgWriteData.value := 0.U.asTypeOf(gen.cloneType)

  for (w <- 0 until numWays) {
    ways(w).io.read(configReadPort).addr   := cfgIdx
    ways(w).io.read(configReadPort).enable := cfgCanStart && io.cfg.valid
    ways(w).io.write.enable := false.B
    ways(w).io.write.addr   := cfgIdx
    ways(w).io.write.data   := cfgWriteData
  }

  when(cfgCanStart && io.cfg.valid) {
    cfgInvReg := io.cfg.invalidate
    cfgIdxReg := cfgIdx
    cfgTagReg := cfgTag
    cfgValReg := io.cfg.value
    state     := sCommit
  }.elsewhen(state === sCommit) {
    val cfgWayReads = (0 until numWays).map(w => ways(w).io.read(configReadPort).data)
    val existingMatches = VecInit((0 until numWays).map(w =>
      validArray(w)(cfgIdxReg) && (cfgWayReads(w).tag === cfgTagReg)
    ))
    val exists      = existingMatches.asUInt.orR
    val existingWay = OHToUInt(existingMatches).pad(wayIdxWidth)

    val freeWays     = VecInit((0 until numWays).map(w => !validArray(w)(cfgIdxReg)))
    val hasFreeWay   = freeWays.asUInt.orR
    val firstFreeWay = PriorityEncoder(freeWays).pad(wayIdxWidth)
    val targetWay    = Mux(exists, existingWay, firstFreeWay)

    when(cfgInvReg) {
      when(exists) {
        validArray(existingWay)(cfgIdxReg) := false.B
      }
    }.otherwise {
      when(exists || hasFreeWay) {
        cfgWriteData.tag   := cfgTagReg
        cfgWriteData.value := cfgValReg
        validArray(targetWay)(cfgIdxReg) := true.B
        for (w <- 0 until numWays) {
          when(targetWay === w.U) {
            ways(w).io.write.enable := true.B
            ways(w).io.write.addr   := cfgIdxReg
            ways(w).io.write.data   := cfgWriteData
          }
        }
      }.otherwise {
        io.cfg.bucketFull := true.B
      }
    }
    state := sIdle
  }

  // ==========================================================================
  // Lookup result resolution (one cycle after lookup.valid)
  // ==========================================================================
  for (p <- 0 until numLookupPorts) {
    val s1_valid = RegNext(io.lookup(p).valid, false.B)
    val s1_idx   = RegEnable(lkpIdx(p), io.lookup(p).valid)
    val s1_tag   = RegEnable(lkpTag(p), io.lookup(p).valid)

    val wayReads = (0 until numWays).map(w => ways(w).io.read(p).data)
    val wayMatches = (0 until numWays).map(w =>
      validArray(w)(s1_idx) && (wayReads(w).tag === s1_tag)
    )
    val matchedData = Mux1H(wayMatches, wayReads)

    io.lookup(p).validOut := s1_valid
    io.lookup(p).hit      := s1_valid && VecInit(wayMatches).asUInt.orR
    io.lookup(p).value    := matchedData.value
  }
}

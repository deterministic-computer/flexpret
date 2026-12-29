package flexpret.core

import chisel3._
import chisel3.util._
import flexpret.core.noc.PortalConfig

/** Signal arrival from the NoC receive demultiplexer. */
class RallypointSignal(val idWidth: Int = PortalConfig.RallypointIdWidth) extends Bundle {
  val valid = Bool()
  val id    = UInt(idWidth.W)
}

/** Await request from the executing hardware thread. */
class RallypointAwaitRequest(
    val threadWidth: Int,
    val idWidth: Int = PortalConfig.RallypointIdWidth
) extends Bundle {
  val valid  = Bool()
  val thread = UInt(threadWidth.W)
  val id     = UInt(idWidth.W)
}

/** Local preallocation/initialization command for a rallypoint counter. */
class RallypointConfigCmd(
    val idWidth: Int = PortalConfig.RallypointIdWidth,
    val counterWidth: Int = 32
) extends Bundle {
  val id           = UInt(idWidth.W)
  val initialCount = UInt(counterWidth.W)
}

/**
  * Core-local rallypoint/semaphore unit.
  *
  * Counters are preallocated from the awaiting core via the configuration port.
  * Incoming signals and awaits atomically update the configured entries using a
  * token model: existing waiters consume arriving tokens first, then a new await
  * consumes or blocks, and any remaining tokens are stored in the counter.
  */
class RallypointUnit(
    val numThreads: Int,
    val threadWidth: Int,
    val numEntries: Int = 16,
    val numSignalPorts: Int = 4,
    val idWidth: Int = PortalConfig.RallypointIdWidth,
    val counterWidth: Int = 32,
    val debug: Boolean = false
) extends Module {
  require(numThreads > 0, "numThreads must be positive")
  require(threadWidth > 0, "threadWidth must be positive")
  require(numEntries > 0, "numEntries must be positive")
  require(numSignalPorts > 0, "numSignalPorts must be positive")
  require(idWidth > 0, "idWidth must be positive")
  require(counterWidth > 0, "counterWidth must be positive")
  require(idWidth == PortalConfig.RallypointIdWidth,
    s"idWidth must equal PortalConfig.RallypointIdWidth (${PortalConfig.RallypointIdWidth})")

  val io = IO(new Bundle {
    /** Preallocation/initialization from the awaiting side's CSR path. */
    val cfg = Flipped(Decoupled(new RallypointConfigCmd(idWidth, counterWidth)))

    /** Signal arrivals from all NoC RX channels. */
    val signalIn = Input(Vec(numSignalPorts, new RallypointSignal(idWidth)))

    /** Current await request from CSR/Execute. */
    val awaitIn = Input(new RallypointAwaitRequest(threadWidth, idWidth))

    /** True when the current await request must block. */
    val awaitWillBlock = Output(Bool())

    /** Signal-driven wake events for blocked threads. */
    val wake = Output(Vec(numThreads, Bool()))

    /** Threads currently blocked waiting on a rallypoint. */
    val blockedThreads = Output(Vec(numThreads, Bool()))

    /** Debug-only diagnostics. */
    val tableFull  = if (debug) Some(Output(Bool())) else None
    val signalMiss = if (debug) Some(Output(Bool())) else None
    val awaitMiss  = if (debug) Some(Output(Bool())) else None
  })

  private val tokenWidth = counterWidth + log2Ceil(numSignalPorts + 1)
  private val maxCount = ((BigInt(1) << counterWidth) - 1).U(counterWidth.W)

  // ==========================================================================
  // Storage
  // ==========================================================================
  val validBits = RegInit(VecInit(Seq.fill(numEntries)(false.B)))
  val entryIds  = RegInit(VecInit(Seq.fill(numEntries)(0.U(idWidth.W))))
  val counts    = RegInit(VecInit(Seq.fill(numEntries)(0.U(counterWidth.W))))
  val waiters   = RegInit(VecInit(Seq.fill(numEntries)(VecInit(Seq.fill(numThreads)(false.B)))))
  // One-hot thread that was most recently woken from this entry.
  val wakeRR    = RegInit(VecInit(Seq.fill(numEntries)(VecInit(Seq.fill(numThreads)(false.B)))))

  // ==========================================================================
  // Configuration decode
  // ==========================================================================
  val cfgMatch = VecInit((0 until numEntries).map { e =>
    validBits(e) && (entryIds(e) === io.cfg.bits.id)
  })
  val cfgFound = cfgMatch.asUInt.orR
  val cfgExistingHasWaiters = (0 until numEntries).map { e =>
    cfgMatch(e) && waiters(e).asUInt.orR
  }.reduce(_ || _)

  val freeOH = Wire(Vec(numEntries, Bool()))
  var freeSeen = false.B
  for (e <- 0 until numEntries) {
    val isFree = !validBits(e)
    freeOH(e) := isFree && !freeSeen
    freeSeen = freeSeen || isFree
  }
  val freeExists = freeSeen

  val cfgRuntimeConflict = (0 until numEntries).map { e =>
    cfgMatch(e) && (
      (0 until numSignalPorts).map { p =>
        io.signalIn(p).valid && (io.signalIn(p).id === entryIds(e))
      }.reduce(_ || _) ||
      (io.awaitIn.valid && (io.awaitIn.id === entryIds(e)))
    )
  }.reduce(_ || _)

  val cfgCanApply = Mux(cfgFound, !cfgExistingHasWaiters, freeExists)
  io.cfg.ready := cfgCanApply && !cfgRuntimeConflict
  val cfgFire = io.cfg.valid && io.cfg.ready

  // ==========================================================================
  // Runtime lookup/update
  // ==========================================================================
  val nextValidBits = Wire(Vec(numEntries, Bool()))
  val nextEntryIds  = Wire(Vec(numEntries, UInt(idWidth.W)))
  val nextCounts    = Wire(Vec(numEntries, UInt(counterWidth.W)))
  val nextWaiters   = Wire(Vec(numEntries, Vec(numThreads, Bool())))
  val nextWakeRR    = Wire(Vec(numEntries, Vec(numThreads, Bool())))
  val entryWake     = Wire(Vec(numEntries, Vec(numThreads, Bool())))
  val entryBlocks   = Wire(Vec(numEntries, Bool()))

  private def priorityGrant(request: Seq[Bool]): Seq[Bool] = {
    request(0) +: (1 until request.length).map { i =>
      request(i) && !request.slice(0, i).foldLeft(false.B)(_ || _)
    }
  }

  private def rrGrant(request: Seq[Bool], lastGrantOH: Seq[Bool]): Seq[Bool] = {
    val mask = false.B +: (1 until lastGrantOH.length).map { i =>
      lastGrantOH.slice(0, i).foldLeft(false.B)(_ || _)
    }
    val maskedRequest = request.zip(mask).map { case (r, m) => r && m }
    val maskedGrant = priorityGrant(maskedRequest)
    val unmaskedGrant = priorityGrant(request)
    val useMasked = maskedRequest.foldLeft(false.B)(_ || _)
    maskedGrant.zip(unmaskedGrant).map { case (mg, ug) => Mux(useMasked, mg, ug) }
  }

  /** Select up to `tokens` waiters, fair round-robin, and return remaining tokens. */
  private def selectWaiters(
      waiterSeq: Seq[Bool],
      lastGrantOH: Seq[Bool],
      tokensIn: UInt
  ): (Seq[Bool], UInt, Seq[Bool]) = {
    var remainingWaiters = waiterSeq
    var lastGrant = lastGrantOH
    var tokens = tokensIn
    var wakeAcc = Seq.fill(numThreads)(false.B)

    // At most every thread can be woken once per cycle.
    for (_ <- 0 until numThreads) {
      val grantOH = rrGrant(remainingWaiters, lastGrant)
      val grantValid = grantOH.foldLeft(false.B)(_ || _)
      val doGrant = grantValid && (tokens =/= 0.U)
      val selected = grantOH.map(g => doGrant && g)

      wakeAcc = wakeAcc.zip(selected).map { case (w, s) => w || s }
      remainingWaiters = remainingWaiters.zip(selected).map { case (r, s) => r && !s }
      lastGrant = lastGrant.zip(grantOH).map { case (l, g) => Mux(doGrant, g, l) }
      tokens = Mux(doGrant, tokens - 1.U, tokens)
    }

    (wakeAcc, tokens, lastGrant)
  }

  for (e <- 0 until numEntries) {
    val curValid = validBits(e)
    val curId    = entryIds(e)
    val curCount = counts(e)
    val curWaiters = (0 until numThreads).map(t => waiters(e)(t))
    val curRR = (0 until numThreads).map(t => wakeRR(e)(t))

    val sigHits = VecInit((0 until numSignalPorts).map { p =>
      io.signalIn(p).valid && curValid && (io.signalIn(p).id === curId)
    })
    val sigCount = PopCount(sigHits)
    val tokensIn = curCount.pad(tokenWidth) + sigCount.pad(tokenWidth)
    val awaitHits = io.awaitIn.valid && curValid && (io.awaitIn.id === curId)

    val (woken, tokensAfterWake, rrAfter) =
      selectWaiters(curWaiters, curRR, tokensIn)

    val awaitConsumes = awaitHits && (tokensAfterWake =/= 0.U)
    val awaitBlocks   = awaitHits && (tokensAfterWake === 0.U)
    val tokensAfterAwait =
      Mux(awaitConsumes, tokensAfterWake - 1.U, tokensAfterWake)
    val saturatedCount = Mux(
      tokensAfterAwait > maxCount.pad(tokenWidth),
      maxCount,
      tokensAfterAwait(counterWidth - 1, 0)
    )

    val waitersAfterWake = VecInit(curWaiters.zip(woken).map {
      case (w, wk) => w && !wk
    })
    val waitersNew = Wire(Vec(numThreads, Bool()))
    waitersNew := waitersAfterWake
    if (numThreads == 1) {
      when(awaitBlocks) { waitersNew(0) := true.B }
    } else {
      when(awaitBlocks) { waitersNew(io.awaitIn.thread) := true.B }
    }

    // Defaults: hold state.
    nextValidBits(e) := curValid
    nextEntryIds(e)  := curId
    nextCounts(e)    := curCount
    nextWaiters(e)   := waiters(e)
    nextWakeRR(e)    := wakeRR(e)
    entryWake(e)     := VecInit(woken)
    entryBlocks(e)   := awaitBlocks

    when(curValid) {
      nextCounts(e)  := saturatedCount
      nextWaiters(e) := waitersNew
      nextWakeRR(e)  := VecInit(rrAfter)
    }

    // Configuration reinitializes an existing idle entry.
    when(cfgFire && cfgMatch(e)) {
      nextValidBits(e) := true.B
      nextEntryIds(e)  := io.cfg.bits.id
      nextCounts(e)    := io.cfg.bits.initialCount
      nextWaiters(e)   := VecInit(Seq.fill(numThreads)(false.B))
      nextWakeRR(e)    := VecInit(Seq.fill(numThreads)(false.B))
    }

    // Configuration allocates into the first free entry.
    when(cfgFire && !cfgFound && freeOH(e)) {
      nextValidBits(e) := true.B
      nextEntryIds(e)  := io.cfg.bits.id
      nextCounts(e)    := io.cfg.bits.initialCount
      nextWaiters(e)   := VecInit(Seq.fill(numThreads)(false.B))
      nextWakeRR(e)    := VecInit(Seq.fill(numThreads)(false.B))
    }
  }

  validBits := nextValidBits
  entryIds  := nextEntryIds
  counts    := nextCounts
  waiters   := nextWaiters
  wakeRR    := nextWakeRR

  for (t <- 0 until numThreads) {
    io.wake(t) := (0 until numEntries).map(e => entryWake(e)(t)).reduce(_ || _)
  }

  val awaitMatched = (0 until numEntries).map { e =>
    validBits(e) && io.awaitIn.valid && (io.awaitIn.id === entryIds(e))
  }.reduce(_ || _)
  val awaitBlockingNow = (0 until numEntries).map(e => entryBlocks(e)).reduce(_ || _)
  io.awaitWillBlock := awaitBlockingNow

  for (tid <- 0 until numThreads) {
    val registeredBlocked = (0 until numEntries).map(e => waiters(e)(tid)).reduce(_ || _)
    val blockingThisCycle = io.awaitIn.valid && awaitBlockingNow &&
      (io.awaitIn.thread === tid.U)
    io.blockedThreads(tid) := registeredBlocked || blockingThisCycle
  }

  if (debug) {
    io.tableFull.get := io.cfg.valid && !cfgFound && !freeExists

    val signalMatched = (0 until numSignalPorts).map { p =>
      (0 until numEntries).map { e =>
        validBits(e) && (entryIds(e) === io.signalIn(p).id)
      }.reduce(_ || _)
    }
    io.signalMiss.get := (0 until numSignalPorts).map { p =>
      io.signalIn(p).valid && !signalMatched(p)
    }.reduce(_ || _)

    io.awaitMiss.get := io.awaitIn.valid && !awaitMatched
  }
}

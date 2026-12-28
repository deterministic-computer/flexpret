package flexpret.core.noc

import chisel3._
import chisel3.util._
import flexpret.core.MMIOWriteIO

/** Thread-tagged store request from Execute to the NoC write forwarder. */
class NocWriteRequest(
    val threadWidth: Int,
    val addrWidth: Int = 32,
    val dataWidth: Int = 32
) extends Bundle {
  val threadId = UInt(threadWidth.W)
  val addr     = UInt(addrWidth.W)
  val data     = UInt(dataWidth.W)
}

/**
  * Buffers stores that cannot be forwarded immediately because the NoC TX
  * pipeline is backpressuring. Each hardware thread has one pending slot so
  * the interface is ready for per-thread scheduling later; for now blockedThreads
  * can be consumed as a stall indicator.
  */
class NocWriteForwarder(
    val numThreads: Int,
    val threadWidth: Int,
    val addrWidth: Int = 32,
    val dataWidth: Int = 32
) extends Module {
  require(numThreads > 0, "numThreads must be positive")

  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new NocWriteRequest(threadWidth, addrWidth, dataWidth)))
    val out = Decoupled(new MMIOWriteIO)
    val blockedThreads = Output(Vec(numThreads, Bool()))
  })

  val pendingValid = RegInit(VecInit(Seq.fill(numThreads)(false.B)))
  val pendingAddr  = Reg(Vec(numThreads, UInt(addrWidth.W)))
  val pendingData  = Reg(Vec(numThreads, UInt(dataWidth.W)))

  val anyPending = pendingValid.asUInt.orR

  // Round-robin pending selection: mask out threads up to and including the
  // last drained thread, then wrap around to unmasked priority if needed.
  val lastGrantOH = RegInit(VecInit(Seq.fill(numThreads)(false.B)))
  val pendingSeq = (0 until numThreads).map(i => pendingValid(i))

  val mask = false.B +: (1 until numThreads).map { i =>
    lastGrantOH.slice(0, i).foldLeft(false.B)(_ || _)
  }
  val maskedRequest = (pendingSeq, mask).zipped.map(_ && _)
  val maskedGrant = priorityGrant(maskedRequest)
  val unmaskedGrant = priorityGrant(pendingSeq)
  val useMaskedGrant = maskedRequest.foldLeft(false.B)(_ || _)
  val grantOH = (maskedGrant, unmaskedGrant).zipped.map(Mux(useMaskedGrant, _, _))
  val grantValid = grantOH.foldLeft(false.B)(_ || _)

  val selectedPendingThread: UInt =
    if (numThreads == 1) 0.U(threadWidth.W)
    else OHToUInt(VecInit(grantOH)).pad(threadWidth)

  // Direct forwarding path when no pending slot is occupied. Keep valid
  // independent of out.ready to follow normal Decoupled semantics.
  val directOffer = !anyPending && io.req.valid && !pendingValid(io.req.bits.threadId)

  io.out.valid := anyPending || directOffer
  io.out.bits.addr := Mux(anyPending, pendingAddr(selectedPendingThread), io.req.bits.addr)
  io.out.bits.data := Mux(anyPending, pendingData(selectedPendingThread), io.req.bits.data)

  // A thread can submit a new store only when it has no pending store.
  io.req.ready := !pendingValid(io.req.bits.threadId)

  for (tid <- 0 until numThreads) {
    io.blockedThreads(tid) := pendingValid(tid)
  }

  // Drain the selected pending slot when accepted by NoC.
  when(anyPending && io.out.fire) {
    pendingValid(selectedPendingThread) := false.B
    lastGrantOH := VecInit(grantOH)
  }

  // Accept into a per-thread pending slot if it was not directly forwarded.
  val capturePending = io.req.fire && !(directOffer && io.out.fire)
  when(capturePending) {
    val tid = io.req.bits.threadId
    pendingValid(tid) := true.B
    pendingAddr(tid)  := io.req.bits.addr
    pendingData(tid)  := io.req.bits.data
  }

  private def priorityGrant(request: Seq[Bool]): Seq[Bool] = {
    request(0) +: (1 until request.length).map { i =>
      request(i) && !request.slice(0, i).foldLeft(false.B)(_ || _)
    }
  }
}

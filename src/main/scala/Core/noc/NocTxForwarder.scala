package flexpret.core.noc

import chisel3._
import chisel3.util._

/**
  * Generic thread-aware TX forwarder.
  *
  * Each thread has one pending slot holding a complete generic command. The
  * forwarder blocks/backpressures a thread when its slot is occupied and drops
  * the thread ID before emitting messages to the transport interface.
  */
class NocTxForwarder(
    val numThreads: Int,
    val threadWidth: Int,
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val offsetWidth: Int = PortalConfig.PortalOffsetWidth,
    val dataWidth: Int = 32,
    val dirWidth: Int = PortalConfig.DirectionWidth
) extends Module {
  require(numThreads > 0, "numThreads must be positive")
  require(threadWidth > 0, "threadWidth must be positive")

  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new NocTxCommand(
      threadWidth,
      idWidth,
      offsetWidth,
      dataWidth,
      dirWidth
    )))
    val out = Decoupled(new NocTxMessage(idWidth, offsetWidth, dataWidth, dirWidth))
    val blockedThreads = Output(Vec(numThreads, Bool()))
  })

  val pendingValid = RegInit(VecInit(Seq.fill(numThreads)(false.B)))
  val pendingCmd   = Reg(Vec(
    numThreads,
    new NocTxCommand(threadWidth, idWidth, offsetWidth, dataWidth, dirWidth)
  ))

  val anyPending = pendingValid.asUInt.orR

  val lastGrantOH = RegInit(VecInit(Seq.fill(numThreads)(false.B)))
  val pendingSeq = (0 until numThreads).map(i => pendingValid(i))

  val mask = false.B +: (1 until numThreads).map { i =>
    lastGrantOH.slice(0, i).foldLeft(false.B)(_ || _)
  }
  val maskedRequest = pendingSeq.zip(mask).map { case (r, m) => r && m }
  val maskedGrant = priorityGrant(maskedRequest)
  val unmaskedGrant = priorityGrant(pendingSeq)
  val useMaskedGrant = maskedRequest.foldLeft(false.B)(_ || _)
  val grantOH = maskedGrant.zip(unmaskedGrant).map { case (mg, ug) => Mux(useMaskedGrant, mg, ug) }
  val grantValid = grantOH.foldLeft(false.B)(_ || _)

  val selectedPendingThread: UInt =
    if (numThreads == 1) 0.U(threadWidth.W)
    else OHToUInt(VecInit(grantOH)).pad(threadWidth)

  val directOffer = !anyPending && io.req.valid && !pendingValid(io.req.bits.threadId)

  io.out.valid := anyPending || directOffer
  io.out.bits := Mux(
    anyPending,
    pendingCmd(selectedPendingThread).message,
    io.req.bits.message
  )

  io.req.ready := !pendingValid(io.req.bits.threadId)

  for (tid <- 0 until numThreads) {
    io.blockedThreads(tid) := pendingValid(tid)
  }

  when(anyPending && io.out.fire) {
    pendingValid(selectedPendingThread) := false.B
    lastGrantOH := VecInit(grantOH)
  }

  val capturePending = io.req.fire && !(directOffer && io.out.fire)
  when(capturePending) {
    val tid = io.req.bits.threadId
    pendingValid(tid) := true.B
    pendingCmd(tid)   := io.req.bits
  }

  private def priorityGrant(request: Seq[Bool]): Seq[Bool] = {
    request(0) +: (1 until request.length).map { i =>
      request(i) && !request.slice(0, i).foldLeft(false.B)(_ || _)
    }
  }
}

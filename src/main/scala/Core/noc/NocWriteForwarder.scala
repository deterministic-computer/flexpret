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
  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new NocWriteRequest(threadWidth, addrWidth, dataWidth)))
    val out = Decoupled(new MMIOWriteIO)
    val blockedThreads = Output(Vec(numThreads, Bool()))
  })

  val pendingValid = RegInit(VecInit(Seq.fill(numThreads)(false.B)))
  val pendingAddr  = Reg(Vec(numThreads, UInt(addrWidth.W)))
  val pendingData  = Reg(Vec(numThreads, UInt(dataWidth.W)))

  val anyPending = pendingValid.asUInt.orR
  val selectedThread = PriorityEncoder(pendingValid)

  // Direct forwarding path when no pending slot is occupied and NoC is ready.
  val directPath = !anyPending && io.out.ready && io.req.valid &&
    !pendingValid(io.req.bits.threadId)

  // Pending slots always drain before accepting a direct request.
  io.out.valid := anyPending || directPath
  io.out.bits.addr := Mux(anyPending, pendingAddr(selectedThread), io.req.bits.addr)
  io.out.bits.data := Mux(anyPending, pendingData(selectedThread), io.req.bits.data)

  // A thread can submit a new store only when it has no pending store.
  io.req.ready := !pendingValid(io.req.bits.threadId)

  for (tid <- 0 until numThreads) {
    io.blockedThreads(tid) := pendingValid(tid)
  }

  // Drain selected pending slot when accepted by NoC.
  when(anyPending && io.out.fire) {
    pendingValid(selectedThread) := false.B
  }

  // Accept into a per-thread pending slot if not directly forwarded.
  val capturePending = io.req.fire && !(directPath && io.out.fire)
  when(capturePending) {
    val tid = io.req.bits.threadId
    pendingValid(tid) := true.B
    pendingAddr(tid)  := io.req.bits.addr
    pendingData(tid)  := io.req.bits.data
  }
}

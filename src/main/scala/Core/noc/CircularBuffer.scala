package flexpret.core.noc

import chisel3._
import chisel3.util._

class CircularBuffer[T <: Data](gen: T, val depth: Int) extends Module {
  require(depth >= 2, "CircularBuffer depth must be at least 2")

  val io = IO(new Bundle {
    val enq        = Flipped(Decoupled(gen))
    val deq        = Decoupled(gen)
    val count      = Output(UInt(log2Ceil(depth + 1).W))
    val almostFull = Output(Bool()) // High when <= 1 free slot remains (registered state)
    val willBeFull = Output(Bool()) // High if buffer will be full on the next clock edge
  })

  // Storage array and circular pointers
  val mem   = Reg(Vec(depth, gen))
  val rdPtr = RegInit(0.U(log2Ceil(depth).W))
  val wrPtr = RegInit(0.U(log2Ceil(depth).W))
  val count = RegInit(0.U(log2Ceil(depth + 1).W))

  val empty = count === 0.U
  val full  = count === depth.U

  // Handshake fire conditions
  io.enq.ready := !full
  io.deq.valid := !empty
  io.deq.bits  := mem(rdPtr)

  val doEnq = io.enq.fire
  val doDeq = io.deq.fire

  // Helper for modulo-depth pointer increment (supports non-power-of-2 depths)
  def nextPtr(ptr: UInt): UInt = Mux(ptr === (depth - 1).U, 0.U, ptr + 1.U)

  when(doEnq) {
    mem(wrPtr) := io.enq.bits
    wrPtr      := nextPtr(wrPtr)
  }

  when(doDeq) {
    rdPtr := nextPtr(rdPtr)
  }

  // Next-cycle occupancy calculation
  val nextCount = MuxCase(count, Seq(
    (doEnq && !doDeq) -> (count + 1.U),
    (!doEnq && doDeq) -> (count - 1.U)
  ))
  count := nextCount

  // Status outputs
  io.count      := count
  io.almostFull := count >= (depth - 1).U
  io.willBeFull := nextCount === depth.U
}
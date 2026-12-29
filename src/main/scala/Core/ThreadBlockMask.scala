package flexpret.core

import chisel3._
import chisel3.util._

/** Combines per-thread NoC and rallypoint blocked masks for the scheduler. */
class ThreadBlockMask(val numThreads: Int) extends Module {
  require(numThreads > 0, "numThreads must be positive")

  val io = IO(new Bundle {
    val nocBlocked        = Input(Vec(numThreads, Bool()))
    val rallypointBlocked = Input(Vec(numThreads, Bool()))
    val threadBlocked     = Output(Vec(numThreads, Bool()))
  })

  for (tid <- 0 until numThreads) {
    io.threadBlocked(tid) := io.nocBlocked(tid) || io.rallypointBlocked(tid)
  }
}

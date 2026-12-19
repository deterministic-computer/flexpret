package flexpret.core.noc

import chisel3._
import chisel3.util._

/**
  * Logical synchronous memory with one write port and multiple independent read ports.
  *
  * FPGA block RAMs have a limited number of physical read ports, so the implementation
  * keeps one SyncReadMem copy per logical read port and broadcasts every write to all copies.
  * Reads are write-through: a read and write to the same address in the same cycle returns
  * the newly written data on the next cycle, hiding the read-during-write hazard from callers.
  */
class MultiReadSyncMem[T <: Data](gen: T, val depth: Int, val numReadPorts: Int) extends Module {
  require(depth > 1, "depth must be greater than 1")
  require(numReadPorts > 0, "numReadPorts must be at least 1")

  val addrWidth = log2Ceil(depth)

  val io = IO(new Bundle {
    val write = new Bundle {
      val enable = Input(Bool())
      val addr   = Input(UInt(addrWidth.W))
      val data   = Input(gen.cloneType)
    }
    val read = Vec(numReadPorts, new Bundle {
      val enable = Input(Bool())
      val addr   = Input(UInt(addrWidth.W))
      val data   = Output(gen.cloneType)
    })
  })

  // Physical storage copies, one per logical read port.
  private val copies = Seq.fill(numReadPorts)(SyncReadMem(depth, gen.cloneType))

  // Every copy receives the same write so all physical copies stay coherent.
  when(io.write.enable) {
    for (copy <- copies) {
      copy.write(io.write.addr, io.write.data)
    }
  }

  // Per-port forwarding registers provide write-through semantics for same-cycle read/write.
  val s1_fwdValid = RegInit(VecInit(Seq.fill(numReadPorts)(false.B)))
  val s1_fwdData  = Reg(Vec(numReadPorts, gen.cloneType))

  for (i <- 0 until numReadPorts) {
    val readData = copies(i).read(io.read(i).addr, io.read(i).enable)

    s1_fwdValid(i) := false.B
    when(io.write.enable && io.read(i).enable && (io.read(i).addr === io.write.addr)) {
      s1_fwdValid(i) := true.B
      s1_fwdData(i)  := io.write.data
    }

    io.read(i).data := Mux(s1_fwdValid(i), s1_fwdData(i), readData)
  }
}

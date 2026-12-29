package flexpret.noc

import chisel3._
import chisel3.util._
import flexpret.core.FlexpretConfiguration
import flexpret.core.noc.{NocFlitType, PortalConfig}

class WWFACell extends RawModule {
  val io = IO(new Bundle {
    val is_requested = Input(Bool())
    val wave_start_strobe = Input(Bool())
    val row_available_in = Input(Bool())
    val column_available_in = Input(Bool())

    val grant = Output(Bool())
    val row_available_out = Output(Bool())
    val column_available_out = Output(Bool())
  })

  val row_available = Wire(Bool())
  val column_available = Wire(Bool())
  val grant = Wire(Bool())

  row_available := io.wave_start_strobe | io.row_available_in
  column_available := io.wave_start_strobe | io.column_available_in

  grant := row_available & column_available & io.is_requested

  io.row_available_out := row_available & (~grant)
  io.column_available_out := column_available & (~grant)
  io.grant := grant
}

class WWFAGridArbiter(val n: Int) extends Module {
  require(n >= 2, "WWFAGridArbiter requires at least 2 ports")

  val io = IO(new Bundle {
    val req   = Input(Vec(n, Vec(n, Bool())))   // req(in_port)(out_port)
    val grant = Output(Vec(n, Vec(n, Bool())))  // grant(in_port)(out_port)
  })

  // 1. Rotating priority pointer k in [0, n - 1]
  val prioPtr = RegInit(0.U(log2Ceil(n).W))
  prioPtr := Mux(prioPtr === (n - 1).U, 0.U, prioPtr + 1.U)

  // 2. Instantiate N x N grid of WWFACells indexed by (input_row i, wave_step w)
  val cells = Seq.fill(n, n)(Module(new WWFACell))

  // Helper for hardware (prioPtr + staticOffset) mod n without a divider
  def addModN(ptr: UInt, staticOffset: Int): UInt = {
    val sum = ptr +& staticOffset.U
    Mux(sum >= n.U, sum - n.U, sum)
  }

  // Helper for hardware (staticBase - prioPtr) mod n without a divider
  def subModN(staticBase: Int, ptr: UInt): UInt = {
    Mux(staticBase.U >= ptr, staticBase.U - ptr, (staticBase + n).U - ptr)
  }

  // 3. Wire requests and loop-free wave tokens across the N x N grid
  for (i <- 0 until n) {
    for (w <- 0 until n) {
      val cell = cells(i)(w)

      // Map physical column: col = (prioPtr + w - i) mod n
      val staticOffset = (((w - i) % n) + n) % n
      val colIdx       = addModN(prioPtr, staticOffset)

      cell.io.is_requested := io.req(i)(colIdx)

      if (w == 0) {
        // Wave 0 starts arbitration for all rows and columns
        cell.io.wave_start_strobe   := true.B
        cell.io.row_available_in    := false.B
        cell.io.column_available_in := false.B
      } else {
        // Waves 1..N-1 receive tokens strictly forward from wave w-1
        val prevRow = (i + n - 1) % n
        cell.io.wave_start_strobe   := false.B
        cell.io.row_available_in    := cells(i)(w - 1).io.row_available_out
        cell.io.column_available_in := cells(prevRow)(w - 1).io.column_available_out
      }
    }
  }

  // 4. Demux wave-domain grants back to physical (input i, output c) ports
  for (i <- 0 until n) {
    val rowWaveGrants = VecInit((0 until n).map(w => cells(i)(w).io.grant))
    for (c <- 0 until n) {
      val staticBase = (c + i) % n
      val waveIdx    = subModN(staticBase, prioPtr)
      io.grant(i)(c) := rowWaveGrants(waveIdx)
    }
  }
}

class CoreInterface(val n: Int = 4, val dataWidth: Int = 32) extends Bundle {
  val data_in_valid               = Input(Bool())              // High when core wants to send
  val data_in_request_target_core = Input(UInt(log2Ceil(n).W)) // Binary target ID (0..3)

  val data_in_target_portal       = Input(UInt(PortalConfig.PortalIdWidth.W))
  val data_in_portal_offset       = Input(UInt(PortalConfig.PortalOffsetWidth.W))
  val data_in_flit_type           = Input(UInt(NocFlitType.Width.W))
  val data_in                     = Input(UInt(dataWidth.W))

  val enable                      = Output(Bool())
  val data_out_present            = Output(Bool())

  val data_out_target_portal      = Output(UInt(PortalConfig.PortalIdWidth.W))
  val data_out_portal_offset      = Output(UInt(PortalConfig.PortalOffsetWidth.W))
  val data_out_flit_type          = Output(UInt(NocFlitType.Width.W))
  val data_out                    = Output(UInt(dataWidth.W))
}

class NoCNode(confHash: UInt, implicit val conf: FlexpretConfiguration, val n: Int = 4, val dataWidth: Int = 32) extends Module {
  val io = IO(new Bundle {
    val core = Vec(n, new CoreInterface(n, dataWidth))
  })

  val arbiter = Module(new WWFAGridArbiter(n))

  // 1. Decode binary target ID into one-hot request row for WWFA
  for (i <- 0 until n) {
    val targetOH = UIntToOH(io.core(i).data_in_request_target_core, n)
    for (j <- 0 until n) {
      arbiter.io.req(i)(j) := io.core(i).data_in_valid && targetOH(j)
    }
  }

  // 2. Drive source enable (at most one bit in grant(i) is ever high)
  for (i <- 0 until n) {
    io.core(i).enable := arbiter.io.grant(i).asUInt.orR
  }

  // 3. Drive destination valid and one-hot data crossbar
  val allDataIn = VecInit(io.core.map(_.data_in))
  val allPortalsIn = VecInit(io.core.map(_.data_in_target_portal))
  val allPortalsOffsetsIn = VecInit(io.core.map(_.data_in_portal_offset))
  val allFlitTypesIn = VecInit(io.core.map(_.data_in_flit_type))
  for (j <- 0 until n) {
    val colGrants = VecInit((0 until n).map(i => arbiter.io.grant(i)(j)))
    io.core(j).data_out_present := colGrants.asUInt.orR
    io.core(j).data_out         := Mux1H(colGrants, allDataIn)
    io.core(j).data_out_target_portal := Mux1H(colGrants, allPortalsIn)
    io.core(j).data_out_portal_offset := Mux1H(colGrants, allPortalsOffsetsIn)
    io.core(j).data_out_flit_type     := Mux1H(colGrants, allFlitTypesIn)
  }
}

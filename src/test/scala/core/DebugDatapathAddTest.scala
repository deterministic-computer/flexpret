package flexpret.core.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import Core.FlexpretConstants._
import flexpret.core._

class DebugDatapathAddTest extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Debug Datapath add"

  val threads = 1
  val conf = FlexpretConfiguration(threads=threads, flex=false, clkFreqMHz=100,
    InstMemConfiguration(bypass=false, sizeKB=512),
    dMemKB=512, mul=false, priv=false, features="all")

  def datapath = new Datapath("h00000000".asUInt(32.W), debug=true)(conf=conf)

  it should "compute add correctly" in {
    test(new Module {
      val datapathModule = Module(datapath)
      datapathModule.io.gpio <> DontCare
      datapathModule.io.bus <> DontCare
      datapathModule.io.int_exts <> DontCare
      datapathModule.io.dmem.data_out := 0.U
      for (tid <- 0 until threads) {
        datapathModule.io.threadBlocked(tid) := false.B
      }
      datapathModule.io.nocWrite.ready := true.B
      datapathModule.io.nocPortalCfg.ready := true.B
      datapathModule.io.nocRallypointCfg.ready := true.B
      datapathModule.io.nocSignal.ready := true.B
      datapathModule.io.awaitBlock := false.B

      val imem = IO(Flipped(new InstMemCoreIO()(conf=conf)))
      datapathModule.io.imem <> imem

      val debugIO = IO(chiselTypeOf(datapathModule.io.debugIO.get))
      debugIO <> datapathModule.io.debugIO.get

      val controlModule = Module(new Control()(conf=conf))
      datapathModule.io.control <> controlModule.io
    }) { c =>
      var alreadyAdded = false
      var lastCycleRS1_1 = -1
      var lastCycleRS2_1 = -1
      for (cycle <- 0 until 10) {
        // Peek address and set values
        lastCycleRS1_1 = c.debugIO.rs1_addr.peek().litValue.toInt
        lastCycleRS2_1 = c.debugIO.rs2_addr.peek().litValue.toInt
        if (lastCycleRS1_1 == 0) {
          c.debugIO.rs1_value.poke(0.U)
        } else if (lastCycleRS1_1 == 1) {
          c.debugIO.rs1_value.poke("h11111111".U)
        } else if (lastCycleRS1_1 == 2) {
          c.debugIO.rs1_value.poke("h22222222".U)
        }
        if (lastCycleRS2_1 == 0) {
          c.debugIO.rs2_value.poke(0.U)
        } else if (lastCycleRS2_1 == 1) {
          c.debugIO.rs2_value.poke("h11111111".U)
        } else if (lastCycleRS2_1 == 2) {
          c.debugIO.rs2_value.poke("h22222222".U)
        }
        // Provide instruction data when imem enabled
        if (c.imem.r.enable.peek().litValue > 0) {
          if (alreadyAdded) {
            c.imem.r.data_out.poke("h00000013".U) // nop
          } else {
            c.imem.r.data_out.poke("h001101b3".U) // add x3, x2, x1
            alreadyAdded = true
          }
        }
        // Step
        c.clock.step()
        // Print debug info
        println(s"Cycle $cycle: rs1_addr=${c.debugIO.rs1_addr.peek()}, rs2_addr=${c.debugIO.rs2_addr.peek()}, alu_res=${c.debugIO.exe_alu_result.peek()}")
      }
    }
  }
}

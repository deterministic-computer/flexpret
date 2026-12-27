/******************************************************************************
File: main.scala
Description: Main function to elaborate the FlexPRET processor.
Author: Michael Zimmer (mzimmer@eecs.berkeley.edu)
Contributors: Edward Wang (edwardw@eecs.berkeley.edu)
License: See LICENSE.txt
******************************************************************************/
package Core

import chisel3._
import circt.stage.ChiselStage

// Remove this eventually...
import flexpret.core.{VerilatorTop, FpgaTop, GridVerilatorTop}
import flexpret.core.FlexpretConfiguration

object CoreMain {

  def verilatorMain(args: Array[String]) : Unit = {
    val configHash = args(0).asUInt(32.W)
    val chiselArgs = args.slice(1, args.length)
    val coreConfig = FlexpretConfiguration.fromFile()

    // Pass configuration to FlexPRET processor.
    ChiselStage.emitSystemVerilogFile(new VerilatorTop(coreConfig, configHash), args = chiselArgs)
  }

  def fpgaMain(args: Array[String]) : Unit = {
    val configHash = args(0).asUInt
    val chiselArgs = args.slice(1, args.length)
    val coreConfig = FlexpretConfiguration.fromFile()

    // Pass configuration to FlexPRET processor.
    ChiselStage.emitSystemVerilogFile(new FpgaTop(coreConfig, configHash), args = chiselArgs)
  } 
    
  def gridMain(args: Array[String]): Unit = {
    val configHash = args(0).asUInt(32.W)
    val gridWidth  = if (args.length > 1) args(1).toInt else 2
    val gridHeight = if (args.length > 2) args(2).toInt else 2
    val chiselArgs = args.slice(3, args.length)
    val coreConfig = FlexpretConfiguration.fromFile()

    ChiselStage.emitSystemVerilogFile(
      new GridVerilatorTop(coreConfig, configHash, gridWidth, gridHeight),
      args = chiselArgs
    )
  }

  def main(args: Array[String]): Unit = {
    if (args.length < 2) {
      sys.error(s"Usage sbt run [target] [configHash]") 
    }
    val target = args(0)
    if (target == "verilator") {
      verilatorMain(args.slice(1, args.length))
    } else if (target == "verilator-grid") {
      gridMain(args.slice(1, args.length))
    } else if (target == "fpga"){
      fpgaMain(args.slice(1, args.length))
    } else {
      sys.error(s"Unrecognized target $target. Currently supports `verilator`, `verilator-grid` and `fpga`")
    }
  } 
}

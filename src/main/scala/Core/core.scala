/******************************************************************************
File: core.scala
Description: FlexPRET Processor (configurable 5-stage RISC-V processor)
Author: Michael Zimmer (mzimmer@eecs.berkeley.edu)
Contributors: Edward Wang (edwardw@eecs.berkeley.edu)
License: See LICENSE.txt
******************************************************************************/
package flexpret.core

import chisel3._
import chisel3.util.log2Ceil
import chisel3.util.MixedVec
import chisel3.util.experimental.loadMemoryFromFileInline
import flexpret.core.noc.{NoCCoreControl, NocWriteForwarder}
import flexpret.noc.CoreInterface

// Remove this eventually
import _root_.Core._
import _root_.Core.FlexpretConstants._


class InstMemBusIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // read/write port
  val addr = Input(UInt(conf.iMemAddrBits.W))
  val enable = Input(Bool())
  val data_out = Output(UInt(32.W))
  val write = Input(Bool())
  val data_in = Input(UInt(32.W))
  val ready = Output(Bool()) // doesn't have priority

  def driveDefaultsFlipped() = {
    addr := 0.U
    enable := false.B
    write := false.B
    data_in := 0.U
  }
}

class DataMemBusIO(implicit conf: FlexpretConfiguration) extends Bundle {
  // read/write port
  val addr = Input(UInt((conf.dMemAddrBits - 2).W)) // assume word aligned
  val enable = Input(Bool())
  val data_out = Output(UInt(32.W))
  val byte_write = Input(Vec(4, Bool()))
  val data_in = Input(UInt(32.W))

  def driveDefaultsFlipped() = {
    addr := 0.U
    enable := false.B
    data_in := 0.U
    byte_write.map(_ := false.B)
  }
}

class BusIO(implicit conf: FlexpretConfiguration) extends Bundle {
  val addr = Input(UInt(conf.busAddrBits.W)) // assume word aligned
  val enable = Input(Bool())
  val data_out = Output(UInt(32.W))
  val write = Input(Bool())
  val data_in = Input(UInt(32.W))

  def driveDefaults(): Unit = {
    data_out := 0.U
  }
}

class HostIO(implicit conf: FlexpretConfiguration) extends Bundle {
  val to_host = Output(Vec(conf.threads, UInt(32.W)))
}

class GPIO(implicit conf: FlexpretConfiguration) extends Bundle {
  val in = MixedVec(conf.gpiPortSizes.map(i => Input(UInt(i.W))).toSeq)
  val out = MixedVec(conf.gpoPortSizes.map(i => Output(UInt(i.W))).toSeq)
}

class CoreIO(implicit val conf: FlexpretConfiguration) extends Bundle {
  val imem_core = if (conf.imemConfig.bypass) Some(Flipped(new InstMemCoreIO)) else None
  val imem_bus = new InstMemBusIO
  val dmem = new DataMemBusIO()
  val bus = Flipped(new BusIO())
  val host = new HostIO()
  val gpio = new GPIO()
  val int_exts = Input(Vec(conf.threads, Bool()))
  val imem_store = Output(Bool())

  // NoC interfaces to the four adjacent NoC nodes.
  val noc = Vec(4, Flipped(new CoreInterface()))
}

class Core(
    confIn: FlexpretConfiguration,
    cfgHash: UInt,
    coreX: Int = 1,
    coreY: Int = 1,
    gridWidth: Int = 3,
    gridHeight: Int = 3
) extends Module {
  implicit val conf = confIn

  val io = IO(new CoreIO)

  val control = Module(new Control())
  val datapath = Module(new Datapath(
    confHash = cfgHash,
    gridWidth = gridWidth,
    gridHeight = gridHeight
  ))
  val imem = if (conf.imemConfig.bypass) None else Some(Module(new ISpm()))
  val dmem = Module(new DSpm(numNocPorts = 4))
  //val dmem = Module(new DSpm_BRAM())

  val noc_core_control = Module(new NoCCoreControl(
    coreX = coreX,
    coreY = coreY,
    gridWidth = gridWidth,
    gridHeight = gridHeight
  ))

  // internal
  datapath.io.control <> control.io
  datapath.io.imem <> (imem match {
    case Some(imem_module) => imem_module.io.core
    case _ => io.imem_core.get
  })
  datapath.io.dmem <> dmem.io.core

  // NoC memory ports connect to the extra DSpm ports.
  for (p <- 0 until 4) {
    noc_core_control.io.memory(p) <> dmem.io.noc(p)
  }
  io.noc <> noc_core_control.io.noc

  // Portal configuration commands from CSR in the EXE stage.
  noc_core_control.io.csr.portalCfg.valid := datapath.io.nocPortalCfg.valid
  noc_core_control.io.csr.portalCfg.bits  := datapath.io.nocPortalCfg.bits
  datapath.io.nocPortalCfg.ready          := noc_core_control.io.csr.portalCfg.ready

  // Thread-aware write forwarder between Execute and the NoC controller.
  //TODO: Think about moving this into the NoC Interface
  val nocWriteForwarder = Module(new NocWriteForwarder(conf.threads, conf.threadBits, 32, 32))

  nocWriteForwarder.io.req.valid := datapath.io.nocWrite.valid
  nocWriteForwarder.io.req.bits  := datapath.io.nocWrite.bits
  datapath.io.nocWrite.ready     := nocWriteForwarder.io.req.ready

  datapath.io.nocBlocked := nocWriteForwarder.io.blockedThreads

  noc_core_control.io.csr.write.valid := nocWriteForwarder.io.out.valid
  noc_core_control.io.csr.write.bits  := nocWriteForwarder.io.out.bits
  nocWriteForwarder.io.out.ready      := noc_core_control.io.csr.write.ready

  // external
  io.imem_bus <> (imem match {
    case Some(imem_module) => imem_module.io.bus
    case _ => DontCare
  })
  io.dmem <> dmem.io.bus
  io.bus <> datapath.io.bus
  io.host <> datapath.io.host
  io.gpio <> datapath.io.gpio
  for (tid <- 0 until conf.threads) {
    datapath.io.int_exts(tid) := io.int_exts(tid)
  }

  io.imem_store := datapath.io.imem_store

  //io.int_exts <> datapath.io.int_exts
}

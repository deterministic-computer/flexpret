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
import flexpret.core.noc.{NoCCoreInterface, NocTxForwarder, NocTxIntent, NocTxPrepare, NocRxDispatch}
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

  val portalUnit = Module(new PortalUnit())
  val nocInterface = Module(new NoCCoreInterface(
    coreX = coreX,
    coreY = coreY,
    gridWidth = gridWidth,
    gridHeight = gridHeight
  ))
  val nocTxPrepare = Module(new NocTxPrepare(conf.threadBits))
  val nocTxForwarder = Module(new NocTxForwarder(conf.threads, conf.threadBits))
  val nocRxDispatch = Module(new NocRxDispatch())
  val rallypointUnit = Module(new RallypointUnit(conf.threads, conf.threadBits))
  val threadBlockMask = Module(new ThreadBlockMask(conf.threads))

  // internal
  datapath.io.control <> control.io
  datapath.io.imem <> (imem match {
    case Some(imem_module) => imem_module.io.core
    case _ => io.imem_core.get
  })
  datapath.io.dmem <> dmem.io.core

  // NoC memory ports connect to the portal unit's RX path.
  for (p <- 0 until 4) {
    portalUnit.io.memory(p) <> dmem.io.noc(p)
  }
  io.noc <> nocInterface.io.noc

  // Portal configuration commands from CSR in the EXE stage.
  portalUnit.io.cfg.valid := datapath.io.nocPortalCfg.valid
  portalUnit.io.cfg.bits  := datapath.io.nocPortalCfg.bits
  datapath.io.nocPortalCfg.ready := portalUnit.io.cfg.ready

  // Rallypoint CSR allocation and await requests.
  rallypointUnit.io.cfg.valid := datapath.io.nocRallypointCfg.valid
  rallypointUnit.io.cfg.bits  := datapath.io.nocRallypointCfg.bits
  datapath.io.nocRallypointCfg.ready := rallypointUnit.io.cfg.ready

  rallypointUnit.io.awaitIn.valid  := datapath.io.nocAwait.valid
  rallypointUnit.io.awaitIn.thread := datapath.io.nocAwait.thread
  rallypointUnit.io.awaitIn.id     := datapath.io.nocAwait.id

  datapath.io.awaitBlock :=
    datapath.io.nocAwait.valid && rallypointUnit.io.awaitWillBlock

  threadBlockMask.io.nocBlocked := nocTxForwarder.io.blockedThreads
  threadBlockMask.io.rallypointBlocked := rallypointUnit.io.blockedThreads
  datapath.io.threadBlocked := threadBlockMask.io.threadBlocked

  // Ordered TX path: write/signal intent -> preparation -> forwarder -> generic NoC interface.
  val writeIntent = Wire(new NocTxIntent(conf.threadBits))
  writeIntent.threadId      := datapath.io.nocWrite.bits.threadId
  writeIntent.isSignal      := false.B
  writeIntent.addr          := datapath.io.nocWrite.bits.addr
  writeIntent.data          := datapath.io.nocWrite.bits.data
  writeIntent.targetDir     := 0.U
  writeIntent.rallypointId  := 0.U

  val txIntent = Wire(new NocTxIntent(conf.threadBits))
  val signalSelected = datapath.io.nocSignal.valid
  when(signalSelected) {
    txIntent := datapath.io.nocSignal.bits
  }.otherwise {
    txIntent := writeIntent
  }

  nocTxPrepare.io.intent.valid :=
    datapath.io.nocSignal.valid || datapath.io.nocWrite.valid
  nocTxPrepare.io.intent.bits  := txIntent
  datapath.io.nocSignal.ready :=
    nocTxPrepare.io.intent.ready && signalSelected
  datapath.io.nocWrite.ready :=
    nocTxPrepare.io.intent.ready && !signalSelected

  portalUnit.io.txLookupReq.valid := nocTxPrepare.io.portalLookupReq.valid
  portalUnit.io.txLookupReq.bits  := nocTxPrepare.io.portalLookupReq.bits
  nocTxPrepare.io.portalLookupResp := portalUnit.io.txLookupResp

  nocTxForwarder.io.req.valid := nocTxPrepare.io.out.valid
  nocTxForwarder.io.req.bits  := nocTxPrepare.io.out.bits
  nocTxPrepare.io.out.ready   := nocTxForwarder.io.req.ready

  nocInterface.io.tx.valid := nocTxForwarder.io.out.valid
  nocInterface.io.tx.bits  := nocTxForwarder.io.out.bits
  nocTxForwarder.io.out.ready := nocInterface.io.tx.ready

  // RX path: generic messages -> protocol dispatch -> Data to PortalUnit.
  for (i <- 0 until 4) {
    nocRxDispatch.io.rxMessages(i).valid := nocInterface.io.rx(i).valid
    nocRxDispatch.io.rxMessages(i).payload.kind := nocInterface.io.rx(i).payload.kind
    nocRxDispatch.io.rxMessages(i).payload.id := nocInterface.io.rx(i).payload.id
    nocRxDispatch.io.rxMessages(i).payload.offset := nocInterface.io.rx(i).payload.offset
    nocRxDispatch.io.rxMessages(i).payload.data := nocInterface.io.rx(i).payload.data

    portalUnit.io.rxMessages(i).valid := nocRxDispatch.io.dataMessages(i).valid
    portalUnit.io.rxMessages(i).payload.kind := nocRxDispatch.io.dataMessages(i).payload.kind
    portalUnit.io.rxMessages(i).payload.id := nocRxDispatch.io.dataMessages(i).payload.id
    portalUnit.io.rxMessages(i).payload.offset := nocRxDispatch.io.dataMessages(i).payload.offset
    portalUnit.io.rxMessages(i).payload.data := nocRxDispatch.io.dataMessages(i).payload.data

    rallypointUnit.io.signalIn(i).valid := nocRxDispatch.io.signalEvents(i).valid
    rallypointUnit.io.signalIn(i).id    := nocRxDispatch.io.signalEvents(i).id
  }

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

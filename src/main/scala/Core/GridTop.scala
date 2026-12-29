package flexpret.core

import chisel3._
import chisel3.util._
import flexpret.{WishboneBus, WishboneMaster, WishboneUart}
import flexpret.noc.NoCNode
import flexpret.core.noc.NocFlitType

/** IO for the parameterized multi-core grid top used by software tests. */
class GridVerilatorTopIO(cfg: FlexpretConfiguration, val gridWidth: Int, val gridHeight: Int) extends Bundle {
  private val numCores = gridWidth * gridHeight

  val gpio = Vec(numCores, new GPIO()(cfg))
  val uart = new Bundle {
    val rx = Input(Vec(numCores, Bool()))
    val tx = Output(Vec(numCores, Bool()))
  }
  val to_host = Output(Vec(numCores * cfg.threads, UInt(32.W)))
  val int_exts = Input(Vec(numCores, Vec(cfg.threads, Bool())))
  val imem_store = Output(Vec(numCores, Bool()))
}

/**
  * Parameterized W x H grid of FlexPRET cores with (W-1) x (H-1) NoC cells.
  *
  * Defaults to a 2x2 core grid with one central NoC node. Each core gets its own
  * Wishbone master/bus/UART so cores remain independent for software tests.
  */
class GridVerilatorTop(
    cfg: FlexpretConfiguration,
    cfgHash: UInt,
    val gridWidth: Int = 2,
    val gridHeight: Int = 2
) extends Module {
  require(gridWidth >= 2, "gridWidth must be at least 2")
  require(gridHeight >= 2, "gridHeight must be at least 2")

  implicit val conf: FlexpretConfiguration = cfg
  val numCores = gridWidth * gridHeight
  val nocWidth = gridWidth - 1
  val nocHeight = gridHeight - 1

  val io = IO(new GridVerilatorTopIO(cfg, gridWidth, gridHeight))

  // Core grid, flattened row-major: index = y * gridWidth + x.
  val cores = Seq.tabulate(numCores) { id =>
    val x = id % gridWidth
    val y = id / gridWidth
    Module(new Core(
      confIn = cfg.copy(coreId = id),
      cfgHash = cfgHash,
      coreX = x,
      coreY = y,
      gridWidth = gridWidth,
      gridHeight = gridHeight
    ))
  }

  // NoC cell grid, flattened: index = cy * nocWidth + cx.
  val nocs = Seq.tabulate(nocWidth * nocHeight) { id =>
    val cx = id % nocWidth
    val cy = id / nocWidth
    Module(new NoCNode(cfgHash, cfg, n = 4, dataWidth = 32))
  }

  def coreAt(x: Int, y: Int): Core = cores(y * gridWidth + x)
  def nocAt(cx: Int, cy: Int): NoCNode = nocs(cy * nocWidth + cx)

  // Per-core peripherals and top-level software-test signals.
  for (id <- 0 until numCores) {
    val core = cores(id)

    val wbMaster = Module(new WishboneMaster(cfg.busAddrBits)(cfg))
    val wbUart   = Module(new WishboneUart()(cfg))
    val wbBus    = Module(new WishboneBus(cfg.busAddrBits, Seq(4)))

    wbMaster.busIO <> core.io.bus
    wbBus.io.wbMaster <> wbMaster.wbIO
    wbBus.io.wbDevices(0) <> wbUart.io.port

    wbUart.ioUart.rx := io.uart.rx(id)
    io.uart.tx(id) := wbUart.ioUart.tx

    core.io.dmem.driveDefaultsFlipped()
    core.io.imem_bus.driveDefaultsFlipped()
    core.io.int_exts <> io.int_exts(id)
    io.gpio(id) <> core.io.gpio
    io.imem_store(id) := core.io.imem_store

    for (tid <- 0 until cfg.threads) {
      io.to_host(id * cfg.threads + tid) := core.io.host.to_host(tid)
    }
  }

  // Generic 2D grid wiring for all core-side NoC ports.
  for (y <- 0 until gridHeight; x <- 0 until gridWidth) {
    val core = coreAt(x, y)

    for (p <- 0 until 4) {
      // Core port encoding: p = Cat(north, east): SW=0, SE=1, NW=2, NE=3.
      val north = (p >> 1) & 1
      val east  = p & 1

      // Adjacent NoC cell lower-left corner relative to this core.
      val cx = x + east - 1
      val cy = y + north - 1

      if (cx >= 0 && cx < nocWidth && cy >= 0 && cy < nocHeight) {
        val noc = nocAt(cx, cy)
        // NoC local core id = Cat(y - cy, x - cx): SW=0, SE=1, NW=2, NE=3.
        val localId = ((y - cy) << 1) | (x - cx)
        core.io.noc(p) <> noc.io.core(localId)
      } else {
        // No NoC node on this side of the grid.
        core.io.noc(p).enable                 := false.B
        core.io.noc(p).data_out_present       := false.B
        core.io.noc(p).data_out_target_portal := 0.U
        core.io.noc(p).data_out_portal_offset := 0.U
        core.io.noc(p).data_out_flit_type     := NocFlitType.Data
        core.io.noc(p).data_out               := 0.U
      }
    }
  }
}

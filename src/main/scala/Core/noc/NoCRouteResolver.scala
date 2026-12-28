package flexpret.core.noc

import chisel3._
import chisel3.util._

/**
  * Combinational resolver from a 4-bit neighbor direction to:
  *   - viaNoC: 2-bit core-side NoC port index (SW=0, SE=1, NW=2, NE=3)
  *   - targetLocalId: 2-bit destination core port index inside that NoC node
  *
  * Orthogonal directions have two candidate NoC cells; the primary is used when its
  * port is available, otherwise the alternate. Diagonal directions have one candidate.
  * portAvailable(b) is high when NoC port b is present for this core (grid boundary).
  */
class NoCRouteResolver extends Module {
  val io = IO(new Bundle {
    val dir           = Input(UInt(PortalConfig.DirectionWidth.W))
    val portAvailable = Input(UInt(4.W))
    val viaNoC        = Output(UInt(2.W))
    val targetLocalId = Output(UInt(2.W))
    val routeValid    = Output(Bool())
  })

  // Direction code: 0 reserved, 1=N, 2=NE, 3=E, 4=SE, 5=S, 6=SW, 7=W, 8=NW.
  // Each entry is (primaryPort, primaryLocalId, alternatePort, alternateLocalId, hasAlternate).
  private val routes = Seq(
    (2, 3, 3, 2, true),   // N
    (3, 3, 3, 3, false),  // NE
    (3, 1, 1, 3, true),   // E
    (1, 1, 1, 1, false),  // SE
    (1, 0, 0, 1, true),   // S
    (0, 0, 0, 0, false),  // SW
    (2, 0, 0, 2, true),   // W
    (2, 2, 2, 2, false)   // NW
  )

  private val primaryPorts    = VecInit(routes.map(r => r._1.U(2.W)))
  private val primaryLocals   = VecInit(routes.map(r => r._2.U(2.W)))
  private val alternatePorts  = VecInit(routes.map(r => r._3.U(2.W)))
  private val alternateLocals = VecInit(routes.map(r => r._4.U(2.W)))
  private val hasAlternate    = VecInit(routes.map(r => (if (r._5) true.B else false.B)))

  private val portAvailable = VecInit((0 until 4).map(p => io.portAvailable(p)))

  val dirValid = (io.dir >= PortalConfig.DirNorth.U) &&
    (io.dir <= PortalConfig.DirNorthWest.U)
  val dirOffset = io.dir - PortalConfig.DirNorth.U
  val dirIdx = Mux(dirValid, dirOffset(2, 0), 0.U(3.W))

  private val primaryAvailable = portAvailable(primaryPorts(dirIdx))
  private val alternateAvailable =
    hasAlternate(dirIdx) && portAvailable(alternatePorts(dirIdx))

  private val useAlternate = !primaryAvailable && alternateAvailable

  io.viaNoC        := Mux(useAlternate, alternatePorts(dirIdx), primaryPorts(dirIdx))
  io.targetLocalId := Mux(useAlternate, alternateLocals(dirIdx), primaryLocals(dirIdx))
  io.routeValid    := dirValid && (primaryAvailable || alternateAvailable)
}

object NoCRouteResolver {
  /** Which of the four core-side NoC ports exist at (x, y) in a W x H core grid. */
  def portAvailableMask(x: Int, y: Int, gridWidth: Int, gridHeight: Int): Int = {
    val sw = if (x > 0 && y > 0) 1 else 0
    val se = if (x < gridWidth - 1 && y > 0) 1 else 0
    val nw = if (x > 0 && y < gridHeight - 1) 1 else 0
    val ne = if (x < gridWidth - 1 && y < gridHeight - 1) 1 else 0
    sw | (se << 1) | (nw << 2) | (ne << 3)
  }
}

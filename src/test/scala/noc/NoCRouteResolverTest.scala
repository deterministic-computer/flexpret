package flexpret.noc.test

import flexpret.core.noc.NoCRouteResolver
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NoCRouteResolverTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  // (primaryPort, primaryLocal, alternatePort, alternateLocal, hasAlternate)
  private val routes = Seq(
    (2, 3, 3, 2, true),   // N  (direction 1)
    (3, 3, 3, 3, false),  // NE (direction 2)
    (3, 1, 1, 3, true),   // E  (direction 3)
    (1, 1, 1, 1, false),  // SE (direction 4)
    (1, 0, 0, 1, true),   // S  (direction 5)
    (0, 0, 0, 0, false),  // SW (direction 6)
    (2, 0, 0, 2, true),   // W  (direction 7)
    (2, 2, 2, 2, false)   // NW (direction 8)
  )

  private val directions = Seq(
    (0, 1), (1, 1), (1, 0), (1, -1),
    (0, -1), (-1, -1), (-1, 0), (-1, 1)
  )

  private def maskOf(ports: Int*): Int = ports.foldLeft(0) { (m, p) => m | (1 << p) }

  "NoCRouteResolver" should "resolve every direction to its primary route when all ports exist" in {
    test(new NoCRouteResolver) { c =>
      c.io.portAvailable.poke(0xF.U)
      for (dir <- 1 to 8) {
        val (pp, pl, _, _, _) = routes(dir - 1)
        c.io.dir.poke(dir.U)
        c.io.routeValid.expect(true.B)
        c.io.viaNoC.expect(pp.U)
        c.io.targetLocalId.expect(pl.U)
      }
    }
  }

  it should "reserve direction 0 and reject out-of-range direction codes" in {
    test(new NoCRouteResolver) { c =>
      c.io.portAvailable.poke(0xF.U)
      for (dir <- Seq(0, 9, 15)) {
        c.io.dir.poke(dir.U)
        c.io.routeValid.expect(false.B)
      }
    }
  }

  it should "fall back to the alternate route for orthogonal directions" in {
    test(new NoCRouteResolver) { c =>
      for (dirIdx <- Seq(0, 2, 4, 6)) {
        val dir = dirIdx + 1
        val (pp, pl, ap, al, _) = routes(dirIdx)
        c.io.dir.poke(dir.U)

        // Only alternate port exists.
        c.io.portAvailable.poke(maskOf(ap).U)
        c.io.routeValid.expect(true.B)
        c.io.viaNoC.expect(ap.U)
        c.io.targetLocalId.expect(al.U)

        // Only primary port exists.
        c.io.portAvailable.poke(maskOf(pp).U)
        c.io.routeValid.expect(true.B)
        c.io.viaNoC.expect(pp.U)
        c.io.targetLocalId.expect(pl.U)
      }
    }
  }

  it should "report no route when no candidate NoC port exists" in {
    test(new NoCRouteResolver) { c =>
      c.io.portAvailable.poke(0.U)
      for (dir <- 1 to 8) {
        c.io.dir.poke(dir.U)
        c.io.routeValid.expect(false.B)
      }
    }
  }

  it should "handle grid boundary availability for all cores and directions" in {
    val gridWidth = 3
    val gridHeight = 3
    test(new NoCRouteResolver) { c =>
      for {
        x <- 0 until gridWidth
        y <- 0 until gridHeight
        dir <- 1 to 8
      } {
        val (dx, dy) = directions(dir - 1)
        val tx = x + dx
        val ty = y + dy
        val targetInside = tx >= 0 && tx < gridWidth && ty >= 0 && ty < gridHeight
        val mask = NoCRouteResolver.portAvailableMask(x, y, gridWidth, gridHeight)
        c.io.dir.poke(dir.U)
        c.io.portAvailable.poke(mask.U)
        c.io.routeValid.expect(targetInside.B)
        if (targetInside) {
          val via  = c.io.viaNoC.peek().litValue.toInt
          val loc  = c.io.targetLocalId.peek().litValue.toInt
          // Selected port must exist, and selected (port, localId) must be a valid route.
          ((mask >> via) & 1) shouldBe 1
          routes(dir - 1) match {
            case (pp, pl, ap, al, true) =>
              Seq((pp, pl), (ap, al)) should contain((via, loc))
            case (pp, pl, _, _, false) =>
              (via, loc) shouldBe ((pp, pl))
          }
        }
      }
    }
  }
}

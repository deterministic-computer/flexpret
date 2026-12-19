package flexpret.noc.test

import flexpret.core.noc.SetAssocPortalTable
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SetAssocPortalTableTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val NumRxPorts = 5

  private def clearLookups(c: SetAssocPortalTable): Unit = {
    for (p <- 0 until c.numLookupPorts) {
      c.io.rxLookup(p).valid.poke(false.B)
      c.io.rxLookup(p).portalId.poke(0.U)
    }
    c.io.txLookup.valid.poke(false.B)
    c.io.txLookup.targetAddr.poke(0.U)
  }

  // Complete a configuration request (issue in idle cycle, commit in next cycle).
  private def configUpdate(
      c: SetAssocPortalTable,
      portal: Int,
      base: Int,
      sizeBits: Int,
      invalidate: Boolean = false
  ): Unit = {
    c.io.cfg.valid.poke(true.B)
    c.io.cfg.invalidate.poke(if (invalidate) true.B else false.B)
    c.io.cfg.portalId.poke(portal.U)
    c.io.cfg.baseAddr.poke(base.U)
    c.io.cfg.sizeBits.poke(sizeBits.U)
    c.io.cfg.ready.expect(true.B)
    c.clock.step()
    c.io.cfg.valid.poke(false.B)
    c.io.cfg.invalidate.poke(false.B)
    c.clock.step()
  }

  private def runRxLookup(
      c: SetAssocPortalTable,
      port: Int,
      portal: Int
  ): Unit = {
    c.io.rxLookup(port).valid.poke(true.B)
    c.io.rxLookup(port).portalId.poke(portal.U)
    c.clock.step()
    c.io.rxLookup(port).valid.poke(false.B)
  }

  private def runTxLookup(
      c: SetAssocPortalTable,
      targetAddr: Int
  ): Unit = {
    c.io.txLookup.valid.poke(true.B)
    c.io.txLookup.targetAddr.poke(targetAddr.U)
    c.clock.step()
    c.io.txLookup.valid.poke(false.B)
  }

  "SetAssocPortalTable" should "insert, hit, miss, and invalidate an entry" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8)

      runRxLookup(c, port = 0, portal = 0x0005)
      c.io.rxLookup(0).validOut.expect(true.B)
      c.io.rxLookup(0).hit.expect(true.B)
      c.io.rxLookup(0).baseAddr.expect(0x1000.U)

      runTxLookup(c, targetAddr = 0x1020)
      c.io.txLookup.validOut.expect(true.B)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0005.U)
      c.io.txLookup.offset.expect(0x20.U)
      c.io.txLookup.baseAddr.expect(0x1000.U)
      c.io.txLookup.sizeBits.expect(8.U)

      runRxLookup(c, port = 0, portal = 0x0006)
      c.io.rxLookup(0).validOut.expect(true.B)
      c.io.rxLookup(0).hit.expect(false.B)

      configUpdate(c, portal = 0x0005, base = 0, sizeBits = 0, invalidate = true)
      runRxLookup(c, port = 0, portal = 0x0005)
      c.io.rxLookup(0).hit.expect(false.B)
      runTxLookup(c, targetAddr = 0x1020)
      c.io.txLookup.hit.expect(false.B)
    }
  }

  it should "serve five concurrent RX lookups to different sets" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)
      for (i <- 0 until NumRxPorts) {
        configUpdate(c, portal = i + 1, base = 0x1000 + i * 0x100, sizeBits = 2)
      }

      for (p <- 0 until NumRxPorts) {
        c.io.rxLookup(p).valid.poke(true.B)
        c.io.rxLookup(p).portalId.poke((p + 1).U)
      }
      c.clock.step()
      clearLookups(c)

      for (p <- 0 until NumRxPorts) {
        c.io.rxLookup(p).validOut.expect(true.B)
        c.io.rxLookup(p).hit.expect(true.B)
        c.io.rxLookup(p).baseAddr.expect((0x1000 + p * 0x100).U)
      }
    }
  }

  it should "serve concurrent RX lookups to different ways of the same set" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      // These four portal IDs all hash to set index 5 but have different tags.
      val portals = Seq(0x0005, 0x0084, 0x0107, 0x0186)
      val bases   = Seq(0x2000, 0x2100, 0x2200, 0x2300)
      for (i <- 0 until 4) {
        configUpdate(c, portal = portals(i), base = bases(i), sizeBits = 4)
      }

      for (p <- 0 until 4) {
        c.io.rxLookup(p).valid.poke(true.B)
        c.io.rxLookup(p).portalId.poke(portals(p).U)
      }
      c.io.rxLookup(4).valid.poke(true.B)
      c.io.rxLookup(4).portalId.poke(portals(0).U)
      c.clock.step()
      clearLookups(c)

      for (p <- 0 until 4) {
        c.io.rxLookup(p).validOut.expect(true.B)
        c.io.rxLookup(p).hit.expect(true.B)
        c.io.rxLookup(p).baseAddr.expect(bases(p).U)
      }
      c.io.rxLookup(4).validOut.expect(true.B)
      c.io.rxLookup(4).hit.expect(true.B)
      c.io.rxLookup(4).baseAddr.expect(bases(0).U)
    }
  }

  it should "perform TX reverse lookups across multiple portal sizes" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      // Sizes: 256 B, 4 KiB, 16 B, and 64 KiB.
      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8)
      configUpdate(c, portal = 0x0006, base = 0x2000, sizeBits = 12)
      configUpdate(c, portal = 0x0007, base = 0x3000, sizeBits = 4)
      configUpdate(c, portal = 0x0008, base = 0x10000, sizeBits = 16)

      runTxLookup(c, targetAddr = 0x1044)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0005.U)
      c.io.txLookup.offset.expect(0x44.U)
      c.io.txLookup.baseAddr.expect(0x1000.U)
      c.io.txLookup.sizeBits.expect(8.U)

      runTxLookup(c, targetAddr = 0x2ABC)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0006.U)
      c.io.txLookup.offset.expect(0xABC.U)
      c.io.txLookup.baseAddr.expect(0x2000.U)
      c.io.txLookup.sizeBits.expect(12.U)

      runTxLookup(c, targetAddr = 0x3008)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0007.U)
      c.io.txLookup.offset.expect(0x8.U)
      c.io.txLookup.baseAddr.expect(0x3000.U)
      c.io.txLookup.sizeBits.expect(4.U)

      runTxLookup(c, targetAddr = 0x1FFFF)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0008.U)
      c.io.txLookup.offset.expect(0xFFFF.U)
      c.io.txLookup.baseAddr.expect(0x10000.U)
      c.io.txLookup.sizeBits.expect(16.U)

      runTxLookup(c, targetAddr = 0x1500)
      c.io.txLookup.hit.expect(false.B)
    }
  }

  it should "clear old and install new reverse mappings when a portal is reconfigured" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)
      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8)
      runTxLookup(c, targetAddr = 0x1040)
      c.io.txLookup.hit.expect(true.B)

      // Move the portal to a new base and size.
      configUpdate(c, portal = 0x0005, base = 0x4000, sizeBits = 10)
      runTxLookup(c, targetAddr = 0x1040)
      c.io.txLookup.hit.expect(false.B)
      runTxLookup(c, targetAddr = 0x4100)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0005.U)
      c.io.txLookup.offset.expect(0x100.U)
      c.io.txLookup.baseAddr.expect(0x4000.U)

      runRxLookup(c, port = 0, portal = 0x0005)
      c.io.rxLookup(0).hit.expect(true.B)
      c.io.rxLookup(0).baseAddr.expect(0x4000.U)
    }
  }

  it should "forward a configuration commit to same-cycle RX and TX lookups" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      // Cycle 0: issue configuration request.
      c.io.cfg.valid.poke(true.B)
      c.io.cfg.invalidate.poke(false.B)
      c.io.cfg.portalId.poke(0x0005.U)
      c.io.cfg.baseAddr.poke(0x8000.U)
      c.io.cfg.sizeBits.poke(6.U)
      c.io.cfg.ready.expect(true.B)
      c.clock.step()

      // Cycle 1: configuration commit and RX/TX lookups in the same cycle.
      c.io.cfg.valid.poke(false.B)
      c.io.rxLookup(0).valid.poke(true.B)
      c.io.rxLookup(0).portalId.poke(0x0005.U)
      c.io.txLookup.valid.poke(true.B)
      c.io.txLookup.targetAddr.poke(0x8010.U)
      c.clock.step()
      clearLookups(c)

      c.io.rxLookup(0).validOut.expect(true.B)
      c.io.rxLookup(0).hit.expect(true.B)
      c.io.rxLookup(0).baseAddr.expect(0x8000.U)

      c.io.txLookup.validOut.expect(true.B)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0005.U)
      c.io.txLookup.offset.expect(0x10.U)
      c.io.txLookup.baseAddr.expect(0x8000.U)
      c.io.txLookup.sizeBits.expect(6.U)
    }
  }

  it should "not block configuration while all RX lookup ports are active" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)
      configUpdate(c, portal = 0x0001, base = 0x1000, sizeBits = 4)

      // Start a second configuration update.
      c.io.cfg.valid.poke(true.B)
      c.io.cfg.invalidate.poke(false.B)
      c.io.cfg.portalId.poke(0x0002.U)
      c.io.cfg.baseAddr.poke(0x2000.U)
      c.io.cfg.sizeBits.poke(4.U)
      c.io.cfg.ready.expect(true.B)
      c.clock.step()

      // While it commits, keep every RX lookup port busy reading the first portal.
      c.io.cfg.valid.poke(false.B)
      for (p <- 0 until NumRxPorts) {
        c.io.rxLookup(p).valid.poke(true.B)
        c.io.rxLookup(p).portalId.poke(0x0001.U)
      }
      c.clock.step()
      clearLookups(c)

      for (p <- 0 until NumRxPorts) {
        c.io.rxLookup(p).hit.expect(true.B)
        c.io.rxLookup(p).baseAddr.expect(0x1000.U)
      }

      // The configuration update completed as well.
      runRxLookup(c, port = 0, portal = 0x0002)
      c.io.rxLookup(0).hit.expect(true.B)
      c.io.rxLookup(0).baseAddr.expect(0x2000.U)
    }
  }

  it should "signal bucketFull when all ways in a set are occupied" in {
    test(new SetAssocPortalTable(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      // Five portal IDs hashing to set index 5 with different tags.
      val portals = Seq(0x0005, 0x0084, 0x0107, 0x0186, 0x0201)
      for (i <- 0 until 4) {
        configUpdate(c, portal = portals(i), base = 0x1000 + i * 0x100, sizeBits = 4)
      }

      c.io.cfg.valid.poke(true.B)
      c.io.cfg.invalidate.poke(false.B)
      c.io.cfg.portalId.poke(portals(4).U)
      c.io.cfg.baseAddr.poke(0x9000.U)
      c.io.cfg.sizeBits.poke(4.U)
      c.io.cfg.ready.expect(true.B)
      c.clock.step()
      c.io.cfg.valid.poke(false.B)
      c.io.cfg.bucketFull.expect(true.B)
      c.clock.step()
      c.io.cfg.bucketFull.expect(false.B)

      runRxLookup(c, port = 0, portal = portals(4))
      c.io.rxLookup(0).hit.expect(false.B)
      runRxLookup(c, port = 0, portal = portals(0))
      c.io.rxLookup(0).hit.expect(true.B)
      c.io.rxLookup(0).baseAddr.expect(0x1000.U)
    }
  }
}

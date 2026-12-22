package flexpret.noc.test

import flexpret.core.noc.PortalLookupTables
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PortalLookupTablesTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val NumRxPorts = 5

  private def clearLookups(c: PortalLookupTables): Unit = {
    for (p <- 0 until c.numLookupPorts) {
      c.io.rxLookup(p).valid.poke(false.B)
      c.io.rxLookup(p).portalId.poke(0.U)
    }
    c.io.txLookup.valid.poke(false.B)
    c.io.txLookup.targetAddr.poke(0.U)
    c.io.txDestLookup.valid.poke(false.B)
    c.io.txDestLookup.portalId.poke(0.U)
  }

  private def configUpdate(
      c: PortalLookupTables,
      portal: Int,
      base: Long,
      sizeBits: Int,
      isSend: Boolean,
      targetDir: Int = 0,
      invalidate: Boolean = false
  ): Unit = {
    c.io.cfg.valid.poke(true.B)
    c.io.cfg.bits.isSend.poke(if (isSend) true.B else false.B)
    c.io.cfg.bits.invalidate.poke(if (invalidate) true.B else false.B)
    c.io.cfg.bits.portalId.poke(portal.U)
    c.io.cfg.bits.baseAddr.poke(base.U(32.W))
    c.io.cfg.bits.sizeBits.poke(sizeBits.U)
    c.io.cfg.bits.targetDir.poke(targetDir.U)
    c.io.cfg.ready.expect(true.B)
    c.clock.step()
    c.io.cfg.valid.poke(false.B)
    c.io.cfg.bits.invalidate.poke(false.B)
    // Allow coordinator + sub-table commit cycles to complete.
    for (_ <- 0 until 5) c.clock.step()
  }

  private def runRxLookup(c: PortalLookupTables, port: Int, portal: Int): Unit = {
    c.io.rxLookup(port).valid.poke(true.B)
    c.io.rxLookup(port).portalId.poke(portal.U)
    c.clock.step()
    c.io.rxLookup(port).valid.poke(false.B)
  }

  private def runTxLookup(c: PortalLookupTables, targetAddr: Int): Unit = {
    c.io.txLookup.valid.poke(true.B)
    c.io.txLookup.targetAddr.poke(targetAddr.U)
    c.clock.step()
    c.io.txLookup.valid.poke(false.B)
  }

  private def runTxDestLookup(c: PortalLookupTables, portal: Int): Unit = {
    c.io.txDestLookup.valid.poke(true.B)
    c.io.txDestLookup.portalId.poke(portal.U)
    c.clock.step()
    c.io.txDestLookup.valid.poke(false.B)
  }

  "PortalLookupTables" should "keep receive and send portal maps separate" in {
    test(new PortalLookupTables(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8, isSend = false)
      runRxLookup(c, port = 0, portal = 0x0005)
      c.io.rxLookup(0).validOut.expect(true.B)
      c.io.rxLookup(0).hit.expect(true.B)
      c.io.rxLookup(0).baseAddr.expect(0x1000.U)
      runTxLookup(c, targetAddr = 0x1020)
      c.io.txLookup.hit.expect(false.B)

      configUpdate(c, portal = 0x0006, base = 0x2000, sizeBits = 8, isSend = true, targetDir = 3)
      runRxLookup(c, port = 0, portal = 0x0006)
      c.io.rxLookup(0).hit.expect(false.B)
      runTxLookup(c, targetAddr = 0x2020)
      c.io.txLookup.validOut.expect(true.B)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0006.U)
      c.io.txLookup.offset.expect(0x20.U)
      c.io.txLookup.baseAddr.expect(0x2000.U)
      c.io.txLookup.sizeBits.expect(8.U)
      runTxDestLookup(c, portal = 0x0006)
      c.io.txDestLookup.validOut.expect(true.B)
      c.io.txDestLookup.hit.expect(true.B)
      c.io.txDestLookup.targetDir.expect(3.U)
    }
  }

  it should "serve concurrent RX lookups to different sets and ways" in {
    test(new PortalLookupTables(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)
      for (i <- 0 until NumRxPorts) {
        configUpdate(c, portal = i + 1, base = 0x1000 + i * 0x100, sizeBits = 4, isSend = false)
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

  it should "use the send-portal window-relative address for high send portals" in {
    test(new PortalLookupTables(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)
      configUpdate(c, portal = 0x0009, base = 0x80001000L, sizeBits = 8, isSend = true, targetDir = 3)
      runTxLookup(c, targetAddr = 0x001044)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0009.U)
      c.io.txLookup.offset.expect(0x44.U)
      c.io.txLookup.baseAddr.expect(0x001000.U)
      runTxDestLookup(c, portal = 0x0009)
      c.io.txDestLookup.hit.expect(true.B)
      c.io.txDestLookup.targetDir.expect(3.U)
    }
  }

  it should "perform TX reverse and destination lookups across portal sizes" in {
    test(new PortalLookupTables(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)

      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8, isSend = true, targetDir = 1)
      configUpdate(c, portal = 0x0006, base = 0x2000, sizeBits = 12, isSend = true, targetDir = 2)
      configUpdate(c, portal = 0x0007, base = 0x3000, sizeBits = 4, isSend = true, targetDir = 7)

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

      runTxLookup(c, targetAddr = 0x3008)
      c.io.txLookup.hit.expect(true.B)
      c.io.txLookup.portalId.expect(0x0007.U)
      c.io.txLookup.offset.expect(0x8.U)

      runTxDestLookup(c, portal = 0x0005)
      c.io.txDestLookup.hit.expect(true.B)
      c.io.txDestLookup.targetDir.expect(1.U)
      runTxDestLookup(c, portal = 0x0007)
      c.io.txDestLookup.hit.expect(true.B)
      c.io.txDestLookup.targetDir.expect(7.U)
    }
  }

  it should "invalidate both reverse and destination mappings for send portals" in {
    test(new PortalLookupTables(numLookupPorts = NumRxPorts)) { c =>
      clearLookups(c)
      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8, isSend = true, targetDir = 4)
      runTxLookup(c, targetAddr = 0x1040)
      c.io.txLookup.hit.expect(true.B)

      configUpdate(c, portal = 0x0005, base = 0x1000, sizeBits = 8, isSend = true, targetDir = 4, invalidate = true)
      runTxLookup(c, targetAddr = 0x1040)
      c.io.txLookup.hit.expect(false.B)
      runTxDestLookup(c, portal = 0x0005)
      c.io.txDestLookup.hit.expect(false.B)
    }
  }
}

package flexpret.core.test

import scala.language.implicitConversions

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import Core.CSRs
import flexpret.core.CSR
import flexpret.core.FlexpretConfiguration

class NocCsrTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val conf = FlexpretConfiguration.defaultCfg().copy(coreId = 5)

  "NoC CSRs" should "expose identity, capabilities, and grid size" in {
    test(new CSR("h0".U(32.W), conf, gridWidth = 4, gridHeight = 5)) { c =>
      implicit def helper(x: CSR): CSRTestHelper = new CSRTestHelper(x)

      c.io.noc_portal_cfg.ready.poke(true.B)

      c.readCSR(CSRs.core_id).litValue shouldBe 5
      c.readCSR(CSRs.noc_capa).litValue shouldBe ((7L << 8) | 1L)
      c.readCSR(CSRs.grid_size).litValue shouldBe ((4L << 16) | 5L)
    }
  }

  it should "pack send and receive portal configuration words" in {
    test(new CSR("h0".U(32.W), conf, gridWidth = 4, gridHeight = 5)) { c =>
      implicit def helper(x: CSR): CSRTestHelper = new CSRTestHelper(x)

      c.io.noc_portal_cfg.ready.poke(true.B)
      c.io.rw.thread.poke(0.U)
      c.io.rw.addr.poke(CSRs.noc_mem_base_addr.U)
      c.io.rw.write.poke(false.B)

      // Stage base and size for a send portal.
      c.writeCSR(CSRs.noc_mem_base_addr, 0x80001000L.U(32.W))
      c.clock.step()
      c.writeCSR(CSRs.noc_mem_size, 256.U)
      c.clock.step()

      // Send portal word: direction 4 (SE) in [31:28], portal ID 0x12345 in [27:0].
      val sendWord = (4L << 28) | 0x12345L
      c.writeCSR(CSRs.noc_send_portal_id, sendWord.U(32.W))
      c.clock.step()
      c.io.rw.write.poke(false.B)

      var waited = 0
      while (!c.io.noc_portal_cfg.valid.peek().litToBoolean && waited < 10) {
        c.clock.step()
        waited += 1
      }
      c.io.noc_portal_cfg.valid.expect(true.B)
      c.io.noc_portal_cfg.bits.isSend.expect(true.B)
      c.io.noc_portal_cfg.bits.targetDir.expect(4.U)
      c.io.noc_portal_cfg.bits.portalId.expect(0x12345L.U(28.W))
      c.io.noc_portal_cfg.bits.baseAddr.expect(0x80001000L.U(32.W))
      c.io.noc_portal_cfg.bits.sizeBits.expect(8.U)
      c.clock.step()

      // Stage base and size for a receive portal in DSPM.
      c.writeCSR(CSRs.noc_mem_base_addr, 0x20000400L.U(32.W))
      c.clock.step()
      c.writeCSR(CSRs.noc_mem_size, 256.U)
      c.clock.step()

      val recvWord = 0x1ABCDEFL
      c.writeCSR(CSRs.noc_receive_portal_id, recvWord.U(32.W))
      c.clock.step()
      c.io.rw.write.poke(false.B)

      waited = 0
      while (!c.io.noc_portal_cfg.valid.peek().litToBoolean && waited < 10) {
        c.clock.step()
        waited += 1
      }
      c.io.noc_portal_cfg.valid.expect(true.B)
      c.io.noc_portal_cfg.bits.isSend.expect(false.B)
      c.io.noc_portal_cfg.bits.targetDir.expect(0.U)
      c.io.noc_portal_cfg.bits.portalId.expect(0x1ABCDEFL.U(28.W))
      c.io.noc_portal_cfg.bits.baseAddr.expect(0x20000400L.U(32.W))
      c.io.noc_portal_cfg.bits.sizeBits.expect(8.U)
    }
  }

  it should "reject reserved direction 0 for send portals" in {
    test(new CSR("h0".U(32.W), conf, gridWidth = 4, gridHeight = 5)) { c =>
      implicit def helper(x: CSR): CSRTestHelper = new CSRTestHelper(x)

      c.io.noc_portal_cfg.ready.poke(true.B)
      c.io.rw.thread.poke(0.U)
      c.io.rw.addr.poke(CSRs.noc_mem_base_addr.U)
      c.io.rw.write.poke(false.B)

      c.writeCSR(CSRs.noc_mem_base_addr, 0x80001000L.U(32.W))
      c.clock.step()
      c.writeCSR(CSRs.noc_mem_size, 256.U)
      c.clock.step()

      val invalidSendWord = 0x12345L // direction 0 is reserved
      c.writeCSR(CSRs.noc_send_portal_id, invalidSendWord.U(32.W))
      c.clock.step()
      c.io.rw.write.poke(false.B)

      for (_ <- 0 until 5) c.clock.step()
      c.io.noc_portal_cfg.valid.expect(false.B)
    }
  }
}

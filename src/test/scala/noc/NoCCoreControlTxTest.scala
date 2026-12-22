package flexpret.noc.test

import flexpret.core.FlexpretConfiguration
import flexpret.core.noc.NoCCoreControl
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NoCCoreControlTxTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  implicit val conf: FlexpretConfiguration = FlexpretConfiguration.defaultCfg()

  private def clearInputs(c: NoCCoreControl): Unit = {
    c.io.csr.portalCfg.valid.poke(false.B)
    c.io.csr.portalCfg.bits.isSend.poke(false.B)
    c.io.csr.portalCfg.bits.invalidate.poke(false.B)
    c.io.csr.portalCfg.bits.portalId.poke(0.U)
    c.io.csr.portalCfg.bits.baseAddr.poke(0.U)
    c.io.csr.portalCfg.bits.sizeBits.poke(0.U)
    c.io.csr.portalCfg.bits.targetDir.poke(0.U)

    c.io.csr.write.valid.poke(false.B)
    c.io.csr.write.bits.addr.poke(0.U)
    c.io.csr.write.bits.data.poke(0.U)

    for (i <- 0 until 4) {
      c.io.noc(i).enable.poke(false.B)
      c.io.noc(i).data_out_present.poke(false.B)
      c.io.noc(i).data_out_target_portal.poke(0.U)
      c.io.noc(i).data_out_portal_offset.poke(0.U)
      c.io.noc(i).data_out.poke(0.U)
      c.io.memory(i).data_out.poke(0.U)
    }
  }

  private def configSendPortal(
      c: NoCCoreControl,
      portal: Int,
      base: Long,
      sizeBits: Int,
      targetDir: Int
  ): Unit = {
    c.io.csr.portalCfg.valid.poke(true.B)
    c.io.csr.portalCfg.bits.isSend.poke(true.B)
    c.io.csr.portalCfg.bits.invalidate.poke(false.B)
    c.io.csr.portalCfg.bits.portalId.poke(portal.U)
    c.io.csr.portalCfg.bits.baseAddr.poke(base.U(32.W))
    c.io.csr.portalCfg.bits.sizeBits.poke(sizeBits.U)
    c.io.csr.portalCfg.bits.targetDir.poke(targetDir.U)
    var waited = 0
    while (!c.io.csr.portalCfg.ready.peek().litToBoolean && waited < 20) {
      c.clock.step()
      waited += 1
    }
    c.io.csr.portalCfg.ready.expect(true.B)
    c.clock.step()
    c.io.csr.portalCfg.valid.poke(false.B)
    for (_ <- 0 until 5) c.clock.step()
  }

  "NoCCoreControl TX path" should "translate a high-window send write and route it to the target NoC" in {
    test(new NoCCoreControl(coreX = 1, coreY = 1, gridWidth = 3, gridHeight = 3)) { c =>
      clearInputs(c)
      // Direction 0 = North; center core routes via port 2 to local target 3.
      configSendPortal(c, portal = 0x0005, base = 0x80001000L, sizeBits = 8, targetDir = 0)

      c.io.csr.write.valid.poke(true.B)
      c.io.csr.write.bits.addr.poke(0x80001044L.U(32.W))
      c.io.csr.write.bits.data.poke(0xCAFEBABEL.U(32.W))
      c.io.csr.write.ready.expect(true.B)
      c.clock.step()
      c.io.csr.write.valid.poke(false.B)

      // Allow reverse lookup, destination lookup, route resolution, and enqueue.
      for (_ <- 0 until 7) c.clock.step()

      for (n <- 0 until 4) {
        val active = c.io.noc(n).data_in_valid.peek().litToBoolean
        if (n == 2) active shouldBe true else active shouldBe false
      }
      c.io.noc(2).data_in_request_target_core.expect(3.U)
      c.io.noc(2).data_in_target_portal.expect(0x0005.U)
      c.io.noc(2).data_in_portal_offset.expect(0x44.U)
      c.io.noc(2).data_in.expect(0xCAFEBABEL.U(32.W))
    }
  }
}

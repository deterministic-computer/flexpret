package flexpret.noc.test

import flexpret.core.FlexpretConfiguration
import flexpret.core.noc.NoCCoreControl
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NoCCoreControlRxTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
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

  private def configReceivePortal(
      c: NoCCoreControl,
      portal: Int,
      base: Int,
      sizeBits: Int
  ): Unit = {
    c.io.csr.portalCfg.valid.poke(true.B)
    c.io.csr.portalCfg.bits.isSend.poke(false.B)
    c.io.csr.portalCfg.bits.invalidate.poke(false.B)
    c.io.csr.portalCfg.bits.portalId.poke(portal.U)
    c.io.csr.portalCfg.bits.baseAddr.poke(base.U)
    c.io.csr.portalCfg.bits.sizeBits.poke(sizeBits.U)
    c.io.csr.portalCfg.bits.targetDir.poke(0.U)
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

  "NoCCoreControl RX path" should "translate portal lookups and write local memory" in {
    test(new NoCCoreControl(coreX = 1, coreY = 1, gridWidth = 3, gridHeight = 3, debug = true)) { c =>
      clearInputs(c)
      configReceivePortal(c, portal = 0x0005, base = 0x1000, sizeBits = 8)

      c.io.noc(0).data_out_present.poke(true.B)
      c.io.noc(0).data_out_target_portal.poke(0x0005.U)
      c.io.noc(0).data_out_portal_offset.poke(0x20.U)
      c.io.noc(0).data_out.poke(0xDEADBEEFL.U(32.W))
      c.clock.step()
      c.io.noc(0).data_out_present.poke(false.B)

      c.io.memory(0).enable.expect(true.B)
      c.io.memory(0).addr.expect(((0x1000 + 0x20) >> 2).U)
      c.io.memory(0).data_in.expect(0xDEADBEEFL.U(32.W))
      for (b <- 0 until 4) c.io.memory(0).byte_write(b).expect(true.B)
      c.io.portal_miss.get(0).expect(false.B)

      c.io.noc(1).data_out_present.poke(true.B)
      c.io.noc(1).data_out_target_portal.poke(0x0123.U)
      c.io.noc(1).data_out_portal_offset.poke(0x4.U)
      c.io.noc(1).data_out.poke(0x12345678.U)
      c.clock.step()
      c.io.noc(1).data_out_present.poke(false.B)

      c.io.memory(1).enable.expect(false.B)
      c.io.portal_miss.get(1).expect(true.B)
    }
  }
}

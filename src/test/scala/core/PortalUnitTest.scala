package flexpret.core.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.{FlexpretConfiguration, PortalUnit}
import flexpret.core.noc.NocFlitType

class PortalUnitTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  implicit val conf: FlexpretConfiguration = FlexpretConfiguration.defaultCfg()

  private def clearInputs(c: PortalUnit): Unit = {
    c.io.cfg.valid.poke(false.B)
    c.io.cfg.bits.isSend.poke(false.B)
    c.io.cfg.bits.invalidate.poke(false.B)
    c.io.cfg.bits.portalId.poke(0.U)
    c.io.cfg.bits.baseAddr.poke(0.U)
    c.io.cfg.bits.sizeBits.poke(0.U)
    c.io.cfg.bits.targetDir.poke(0.U)

    c.io.txLookupReq.valid.poke(false.B)
    c.io.txLookupReq.bits.addr.poke(0.U)

    for (i <- 0 until c.number_neighbor_nocs) {
      c.io.rxMessages(i).valid.poke(false.B)
      c.io.rxMessages(i).payload.kind.poke(NocFlitType.Data)
      c.io.rxMessages(i).payload.id.poke(0.U)
      c.io.rxMessages(i).payload.offset.poke(0.U)
      c.io.rxMessages(i).payload.data.poke(0.U)
      c.io.memory(i).data_out.poke(0.U)
    }
  }

  private def configPortal(
      c: PortalUnit,
      portal: Int,
      base: Long,
      sizeBits: Int,
      isSend: Boolean,
      targetDir: Int
  ): Unit = {
    c.io.cfg.valid.poke(true.B)
    c.io.cfg.bits.isSend.poke(isSend.B)
    c.io.cfg.bits.invalidate.poke(false.B)
    c.io.cfg.bits.portalId.poke(portal.U)
    c.io.cfg.bits.baseAddr.poke(base.U(32.W))
    c.io.cfg.bits.sizeBits.poke(sizeBits.U)
    c.io.cfg.bits.targetDir.poke(targetDir.U)
    var waited = 0
    while (!c.io.cfg.ready.peek().litToBoolean && waited < 20) {
      c.clock.step()
      waited += 1
    }
    c.io.cfg.ready.expect(true.B)
    c.clock.step()
    c.io.cfg.valid.poke(false.B)
    for (_ <- 0 until 5) c.clock.step()
  }

  "PortalUnit" should "translate send-window writes through reverse lookup" in {
    test(new PortalUnit()) { c =>
      clearInputs(c)
      configPortal(c, portal = 0x0005, base = 0x80001000L, sizeBits = 8,
        isSend = true, targetDir = 1)

      c.io.txLookupReq.valid.poke(true.B)
      c.io.txLookupReq.bits.addr.poke(0x80001044L.U(32.W))
      c.clock.step()
      c.io.txLookupReq.valid.poke(false.B)

      c.io.txLookupResp.valid.expect(true.B)
      c.io.txLookupResp.hit.expect(true.B)
      c.io.txLookupResp.targetDir.expect(1.U)
      c.io.txLookupResp.portalId.expect(0x0005.U(28.W))
      c.io.txLookupResp.offset.expect(0x44.U)
    }
  }

  it should "miss for writes outside the send-portal window" in {
    test(new PortalUnit()) { c =>
      clearInputs(c)
      c.io.txLookupReq.valid.poke(true.B)
      c.io.txLookupReq.bits.addr.poke(0x20000000L.U(32.W))
      c.clock.step()
      c.io.txLookupReq.valid.poke(false.B)
      c.io.txLookupResp.hit.expect(false.B)
    }
  }

  it should "translate Data messages into DSPM memory writes" in {
    test(new PortalUnit(debug = true)) { c =>
      clearInputs(c)
      configPortal(c, portal = 0x0005, base = 0x1000, sizeBits = 8,
        isSend = false, targetDir = 0)

      c.io.rxMessages(0).valid.poke(true.B)
      c.io.rxMessages(0).payload.kind.poke(NocFlitType.Data)
      c.io.rxMessages(0).payload.id.poke(0x0005.U)
      c.io.rxMessages(0).payload.offset.poke(0x20.U)
      c.io.rxMessages(0).payload.data.poke(0xDEADBEEFL.U(32.W))
      c.clock.step()
      c.io.rxMessages(0).valid.poke(false.B)

      c.io.memory(0).enable.expect(true.B)
      c.io.memory(0).addr.expect(((0x1000 + 0x20) >> 2).U)
      c.io.memory(0).data_in.expect(0xDEADBEEFL.U(32.W))
      for (b <- 0 until 4) c.io.memory(0).byte_write(b).expect(true.B)
      c.io.portal_miss.get(0).expect(false.B)

      c.io.rxMessages(1).valid.poke(true.B)
      c.io.rxMessages(1).payload.kind.poke(NocFlitType.Data)
      c.io.rxMessages(1).payload.id.poke(0x0123.U)
      c.io.rxMessages(1).payload.offset.poke(0x4.U)
      c.io.rxMessages(1).payload.data.poke(0x12345678.U)
      c.clock.step()
      c.io.rxMessages(1).valid.poke(false.B)

      c.io.memory(1).enable.expect(false.B)
      c.io.portal_miss.get(1).expect(true.B)
    }
  }

  it should "ignore non-Data RX messages" in {
    test(new PortalUnit()) { c =>
      clearInputs(c)
      configPortal(c, portal = 0x0005, base = 0x1000, sizeBits = 8,
        isSend = false, targetDir = 0)

      c.io.rxMessages(0).valid.poke(true.B)
      c.io.rxMessages(0).payload.kind.poke(NocFlitType.Signal)
      c.io.rxMessages(0).payload.id.poke(0x0005.U)
      c.io.rxMessages(0).payload.offset.poke(0x20.U)
      c.io.rxMessages(0).payload.data.poke(0xDEADBEEFL.U(32.W))
      c.clock.step()
      c.io.rxMessages(0).valid.poke(false.B)

      c.io.memory(0).enable.expect(false.B)
    }
  }
}

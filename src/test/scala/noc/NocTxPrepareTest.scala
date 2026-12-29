package flexpret.noc.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.noc.{NocFlitType, NocTxPrepare}

class NocTxPrepareTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def clearInputs(c: NocTxPrepare): Unit = {
    c.io.intent.valid.poke(false.B)
    c.io.intent.bits.threadId.poke(0.U)
    c.io.intent.bits.isSignal.poke(false.B)
    c.io.intent.bits.addr.poke(0.U)
    c.io.intent.bits.data.poke(0.U)
    c.io.intent.bits.targetDir.poke(0.U)
    c.io.intent.bits.rallypointId.poke(0.U)
    c.io.portalLookupResp.valid.poke(false.B)
    c.io.portalLookupResp.hit.poke(false.B)
    c.io.portalLookupResp.targetDir.poke(0.U)
    c.io.portalLookupResp.portalId.poke(0.U)
    c.io.portalLookupResp.offset.poke(0.U)
    c.io.out.ready.poke(false.B)
  }

  private def pokeWriteIntent(c: NocTxPrepare, tid: Int, addr: Long, data: Int): Unit = {
    c.io.intent.bits.threadId.poke(tid.U)
    c.io.intent.bits.isSignal.poke(false.B)
    c.io.intent.bits.addr.poke(addr.U(32.W))
    c.io.intent.bits.data.poke(data.U)
    c.io.intent.bits.targetDir.poke(0.U)
    c.io.intent.bits.rallypointId.poke(0.U)
  }

  private def pokeSignalIntent(c: NocTxPrepare, tid: Int, dir: Int, rpId: Int): Unit = {
    c.io.intent.bits.threadId.poke(tid.U)
    c.io.intent.bits.isSignal.poke(true.B)
    c.io.intent.bits.addr.poke(0.U)
    c.io.intent.bits.data.poke(0.U)
    c.io.intent.bits.targetDir.poke(dir.U)
    c.io.intent.bits.rallypointId.poke(rpId.U)
  }

  private def pokeWriteResp(c: NocTxPrepare, dir: Int, portal: Int, offset: Int): Unit = {
    c.io.portalLookupResp.valid.poke(true.B)
    c.io.portalLookupResp.hit.poke(true.B)
    c.io.portalLookupResp.targetDir.poke(dir.U)
    c.io.portalLookupResp.portalId.poke(portal.U)
    c.io.portalLookupResp.offset.poke(offset.U)
  }

  "NocTxPrepare" should "translate a write and delay a signal by the same latency" in {
    test(new NocTxPrepare(threadWidth = 2)) { c =>
      clearInputs(c)

      // Cycle 0: accept write intent.
      c.io.intent.valid.poke(true.B)
      pokeWriteIntent(c, tid = 1, addr = 0x80001044L, data = 0xCAFE)
      c.io.intent.ready.expect(true.B)
      c.io.portalLookupReq.valid.expect(true.B)
      c.clock.step()

      // Cycle 1: write lookup response arrives; accept signal intent.
      c.io.intent.valid.poke(true.B)
      pokeSignalIntent(c, tid = 1, dir = 2, rpId = 0x12345)
      pokeWriteResp(c, dir = 1, portal = 5, offset = 0x44)
      c.io.intent.ready.expect(true.B)
      c.clock.step()
      c.io.intent.valid.poke(false.B)
      c.io.portalLookupResp.valid.poke(false.B)

      // Cycle 2: write message is at output first.
      c.io.out.valid.expect(true.B)
      c.io.out.bits.threadId.expect(1.U)
      c.io.out.bits.message.targetDir.expect(1.U)
      c.io.out.bits.message.payload.kind.expect(NocFlitType.Data)
      c.io.out.bits.message.payload.id.expect(5.U)
      c.io.out.bits.message.payload.offset.expect(0x44.U)
      c.io.out.bits.message.payload.data.expect(0xCAFE.U)

      c.io.out.ready.poke(true.B)
      c.clock.step()

      // Cycle 3: signal follows the write.
      c.io.out.valid.expect(true.B)
      c.io.out.bits.threadId.expect(1.U)
      c.io.out.bits.message.targetDir.expect(2.U)
      c.io.out.bits.message.payload.kind.expect(NocFlitType.Signal)
      c.io.out.bits.message.payload.id.expect(0x12345.U)
      c.io.out.bits.message.payload.offset.expect(0.U)
      c.io.out.bits.message.payload.data.expect(0.U)
      c.clock.step()
      c.io.out.valid.expect(false.B)
    }
  }

  it should "preserve signal-before-write order" in {
    test(new NocTxPrepare(threadWidth = 2)) { c =>
      clearInputs(c)

      c.io.intent.valid.poke(true.B)
      pokeSignalIntent(c, tid = 0, dir = 2, rpId = 7)
      c.io.intent.ready.expect(true.B)
      c.clock.step()

      c.io.intent.valid.poke(true.B)
      pokeWriteIntent(c, tid = 0, addr = 0x80001000L, data = 0xBEEF)
      pokeWriteResp(c, dir = 1, portal = 1, offset = 0)
      c.io.intent.ready.expect(true.B)
      c.clock.step()
      c.io.intent.valid.poke(false.B)
      c.io.portalLookupResp.valid.poke(false.B)

      c.io.out.ready.poke(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.message.payload.kind.expect(NocFlitType.Signal)
      c.clock.step()

      c.io.out.valid.expect(true.B)
      c.io.out.bits.message.payload.kind.expect(NocFlitType.Data)
      c.clock.step()
    }
  }

  it should "not emit a message for a portal lookup miss and not reorder later signal" in {
    test(new NocTxPrepare(threadWidth = 2)) { c =>
      clearInputs(c)

      c.io.intent.valid.poke(true.B)
      pokeWriteIntent(c, tid = 0, addr = 0x80001000L, data = 0x1)
      c.clock.step()

      c.io.intent.valid.poke(true.B)
      pokeSignalIntent(c, tid = 0, dir = 3, rpId = 9)
      // Lookup miss for the write.
      c.io.portalLookupResp.valid.poke(true.B)
      c.io.portalLookupResp.hit.poke(false.B)
      c.clock.step()
      c.io.intent.valid.poke(false.B)
      c.io.portalLookupResp.valid.poke(false.B)

      c.io.out.ready.poke(true.B)
      c.io.out.valid.expect(false.B)
      c.clock.step()
      c.io.out.valid.expect(true.B)
      c.io.out.bits.message.payload.kind.expect(NocFlitType.Signal)
      c.io.out.bits.message.payload.id.expect(9.U)
      c.clock.step()
      c.io.out.valid.expect(false.B)
    }
  }

  it should "backpressure intents when the preparation queue is full" in {
    test(new NocTxPrepare(threadWidth = 2, queueDepth = 2)) { c =>
      clearInputs(c)

      // First write fills s1.
      c.io.intent.valid.poke(true.B)
      pokeWriteIntent(c, tid = 0, addr = 0x80001000L, data = 1)
      c.clock.step()

      // Second write accepted while first is enqueued.
      pokeWriteIntent(c, tid = 0, addr = 0x80001004L, data = 2)
      pokeWriteResp(c, dir = 1, portal = 5, offset = 0)
      c.io.intent.ready.expect(true.B)
      c.clock.step()

      // Queue now full; no newer intent can bypass.
      c.io.intent.ready.expect(false.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.message.payload.data.expect(1.U)

      c.io.out.ready.poke(true.B)
      c.clock.step()
      c.io.out.valid.expect(true.B)
      c.io.out.bits.message.payload.data.expect(2.U)
      c.clock.step()
      c.io.out.valid.expect(false.B)
    }
  }
}

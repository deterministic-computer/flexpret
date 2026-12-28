package flexpret.noc.test

import flexpret.core.noc.NocWriteForwarder
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NocWriteForwarderTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def clear(c: NocWriteForwarder): Unit = {
    c.io.req.valid.poke(false.B)
    c.io.req.bits.threadId.poke(0.U)
    c.io.req.bits.addr.poke(0.U)
    c.io.req.bits.data.poke(0.U)
    c.io.out.ready.poke(false.B)
  }

  "NocWriteForwarder" should "forward directly when the NoC write port is ready" in {
    test(new NocWriteForwarder(numThreads = 2, threadWidth = 1)) { c =>
      clear(c)
      c.io.out.ready.poke(true.B)
      c.io.req.valid.poke(true.B)
      c.io.req.bits.threadId.poke(0.U)
      c.io.req.bits.addr.poke(0x80001000L.U(32.W))
      c.io.req.bits.data.poke(0x1234.U)

      c.io.req.ready.expect(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.addr.expect(0x80001000L.U(32.W))
      c.io.out.bits.data.expect(0x1234.U)
      c.io.blockedThreads(0).expect(false.B)
      c.clock.step()
    }
  }

  it should "capture and drain a pending per-thread store" in {
    test(new NocWriteForwarder(numThreads = 2, threadWidth = 1)) { c =>
      clear(c)
      c.io.req.valid.poke(true.B)
      c.io.req.bits.threadId.poke(1.U)
      c.io.req.bits.addr.poke(0x80001004L.U(32.W))
      c.io.req.bits.data.poke(0xCAFE.U)
      c.io.req.ready.expect(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.addr.expect(0x80001004L.U(32.W))
      c.io.out.bits.data.expect(0xCAFE.U)
      c.clock.step()
      c.io.req.valid.poke(false.B)

      // Pending slot for thread 1 blocks it and presents the store on out.
      c.io.blockedThreads(0).expect(false.B)
      c.io.blockedThreads(1).expect(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.addr.expect(0x80001004L.U(32.W))
      c.io.out.bits.data.expect(0xCAFE.U)
      c.io.out.ready.expect(false.B)

      // Same thread cannot submit another store while pending.
      c.io.req.valid.poke(true.B)
      c.io.req.bits.threadId.poke(1.U)
      c.io.req.ready.expect(false.B)
      c.io.req.valid.poke(false.B)

      // Drain pending slot.
      c.io.out.ready.poke(true.B)
      c.clock.step()
      c.io.blockedThreads(1).expect(false.B)
      c.io.out.valid.expect(false.B)
    }
  }

  it should "drain pending stores in round-robin order across threads" in {
    test(new NocWriteForwarder(numThreads = 4, threadWidth = 2)) { c =>
      clear(c)
      // Fill all four pending slots while out is not ready.
      for (tid <- 0 until 4) {
        c.io.req.valid.poke(true.B)
        c.io.req.bits.threadId.poke(tid.U)
        c.io.req.bits.addr.poke((0x80001000L + tid).U(32.W))
        c.io.req.bits.data.poke((0x100 + tid).U)
        c.io.req.ready.expect(true.B)
        c.clock.step()
      }
      c.io.req.valid.poke(false.B)

      // Drain four pending slots; order should rotate fairly.
      c.io.out.ready.poke(true.B)
      for (tid <- 0 until 4) {
        c.io.out.valid.expect(true.B)
        c.io.out.bits.addr.expect((0x80001000L + tid).U(32.W))
        c.io.out.bits.data.expect((0x100 + tid).U)
        c.clock.step()
      }

      // Next cycle should wrap around to thread 0 after refilling.
      for (tid <- 0 until 4) {
        c.io.req.valid.poke(true.B)
        c.io.req.bits.threadId.poke(tid.U)
        c.io.req.bits.addr.poke((0x80002000L + tid).U(32.W))
        c.io.req.bits.data.poke((0x200 + tid).U)
        c.io.req.ready.expect(true.B)
        c.io.out.valid.expect(true.B)
        // Drain immediately while refilling.
        c.io.out.bits.addr.expect((0x80002000L + tid).U(32.W))
        c.clock.step()
      }
      c.io.req.valid.poke(false.B)
      c.io.out.ready.poke(false.B)
    }
  }
}

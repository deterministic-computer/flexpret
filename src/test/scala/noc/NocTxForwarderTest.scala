package flexpret.noc.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.noc.{NocFlitType, NocTxForwarder}

class NocTxForwarderTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def clear(c: NocTxForwarder): Unit = {
    c.io.req.valid.poke(false.B)
    c.io.req.bits.threadId.poke(0.U)
    c.io.req.bits.message.targetDir.poke(0.U)
    c.io.req.bits.message.payload.kind.poke(NocFlitType.Data)
    c.io.req.bits.message.payload.id.poke(0.U)
    c.io.req.bits.message.payload.offset.poke(0.U)
    c.io.req.bits.message.payload.data.poke(0.U)
    c.io.out.ready.poke(false.B)
  }

  private def pokeWrite(
      c: NocTxForwarder,
      tid: Int,
      id: Int,
      offset: Int,
      data: Int
  ): Unit = {
    c.io.req.bits.threadId.poke(tid.U)
    c.io.req.bits.message.targetDir.poke(1.U)
    c.io.req.bits.message.payload.kind.poke(NocFlitType.Data)
    c.io.req.bits.message.payload.id.poke(id.U)
    c.io.req.bits.message.payload.offset.poke(offset.U)
    c.io.req.bits.message.payload.data.poke(data.U)
  }

  "NocTxForwarder" should "forward directly and drop the thread ID" in {
    test(new NocTxForwarder(numThreads = 2, threadWidth = 1)) { c =>
      clear(c)
      c.io.out.ready.poke(true.B)
      c.io.req.valid.poke(true.B)
      pokeWrite(c, tid = 0, id = 0x5, offset = 0x44, data = 0x1234)

      c.io.req.ready.expect(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.payload.kind.expect(NocFlitType.Data)
      c.io.out.bits.payload.id.expect(0x5.U)
      c.io.out.bits.payload.offset.expect(0x44.U)
      c.io.out.bits.payload.data.expect(0x1234.U)
      c.io.blockedThreads(0).expect(false.B)
      c.clock.step()
    }
  }

  it should "capture and drain a pending per-thread generic command" in {
    test(new NocTxForwarder(numThreads = 2, threadWidth = 1)) { c =>
      clear(c)
      c.io.req.valid.poke(true.B)
      pokeWrite(c, tid = 1, id = 0x6, offset = 0x0, data = 0xCAFE)
      c.io.req.ready.expect(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.payload.data.expect(0xCAFE.U)
      c.clock.step()
      c.io.req.valid.poke(false.B)

      c.io.blockedThreads(0).expect(false.B)
      c.io.blockedThreads(1).expect(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.ready.expect(false.B)

      // Same thread cannot submit another command while pending.
      c.io.req.valid.poke(true.B)
      c.io.req.bits.threadId.poke(1.U)
      c.io.req.ready.expect(false.B)
      c.io.req.valid.poke(false.B)

      c.io.out.ready.poke(true.B)
      c.clock.step()
      c.io.blockedThreads(1).expect(false.B)
      c.io.out.valid.expect(false.B)
    }
  }

  it should "preserve a pending Signal command" in {
    test(new NocTxForwarder(numThreads = 2, threadWidth = 1)) { c =>
      clear(c)
      c.io.req.valid.poke(true.B)
      c.io.req.bits.threadId.poke(0.U)
      c.io.req.bits.message.targetDir.poke(2.U)
      c.io.req.bits.message.payload.kind.poke(NocFlitType.Signal)
      c.io.req.bits.message.payload.id.poke(0x12345.U)
      c.io.req.ready.expect(true.B)
      c.clock.step()
      c.io.req.valid.poke(false.B)

      c.io.out.valid.expect(true.B)
      c.io.out.bits.payload.kind.expect(NocFlitType.Signal)
      c.io.out.bits.payload.id.expect(0x12345.U)
      c.io.out.bits.payload.offset.expect(0.U)
      c.io.out.bits.payload.data.expect(0.U)
      c.io.out.ready.expect(false.B)

      c.io.out.ready.poke(true.B)
      c.clock.step()
      c.io.out.valid.expect(false.B)
    }
  }

  it should "drain pending commands in round-robin order across threads" in {
    test(new NocTxForwarder(numThreads = 4, threadWidth = 2)) { c =>
      clear(c)
      for (tid <- 0 until 4) {
        c.io.req.valid.poke(true.B)
        pokeWrite(c, tid = tid, id = tid + 1, offset = tid, data = 0x100 + tid)
        c.io.req.ready.expect(true.B)
        c.clock.step()
      }
      c.io.req.valid.poke(false.B)

      c.io.out.ready.poke(true.B)
      for (tid <- 0 until 4) {
        c.io.out.valid.expect(true.B)
        c.io.out.bits.payload.id.expect((tid + 1).U)
        c.io.out.bits.payload.data.expect((0x100 + tid).U)
        c.clock.step()
      }

      for (tid <- 0 until 4) {
        c.io.req.valid.poke(true.B)
        pokeWrite(c, tid = tid, id = tid + 5, offset = tid, data = 0x200 + tid)
        c.io.req.ready.expect(true.B)
        c.io.out.valid.expect(true.B)
        c.io.out.bits.payload.data.expect((0x200 + tid).U)
        c.clock.step()
      }
      c.io.req.valid.poke(false.B)
      c.io.out.ready.poke(false.B)
    }
  }
}

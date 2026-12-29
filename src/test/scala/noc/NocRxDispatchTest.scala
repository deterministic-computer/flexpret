package flexpret.noc.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.noc.{NocFlitType, NocRxDispatch}

class NocRxDispatchTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def clearInputs(c: NocRxDispatch): Unit = {
    for (i <- 0 until c.number_neighbor_nocs) {
      c.io.rxMessages(i).valid.poke(false.B)
      c.io.rxMessages(i).payload.kind.poke(NocFlitType.Data)
      c.io.rxMessages(i).payload.id.poke(0.U)
      c.io.rxMessages(i).payload.offset.poke(0.U)
      c.io.rxMessages(i).payload.data.poke(0.U)
    }
  }

  "NocRxDispatch" should "send Data messages directly to PortalUnit" in {
    test(new NocRxDispatch()) { c =>
      clearInputs(c)
      c.io.rxMessages(0).valid.poke(true.B)
      c.io.rxMessages(0).payload.kind.poke(NocFlitType.Data)
      c.io.rxMessages(0).payload.id.poke(0x12.U)
      c.io.rxMessages(0).payload.offset.poke(0x4.U)
      c.io.rxMessages(0).payload.data.poke(0xABCD.U)

      c.io.dataMessages(0).valid.expect(true.B)
      c.io.dataMessages(0).payload.kind.expect(NocFlitType.Data)
      c.io.dataMessages(0).payload.id.expect(0x12.U)
      c.io.dataMessages(0).payload.offset.expect(0x4.U)
      c.io.dataMessages(0).payload.data.expect(0xABCD.U)
      c.io.signalEvents(0).valid.expect(false.B)
    }
  }

  it should "delay and emit Signal events by one cycle" in {
    test(new NocRxDispatch()) { c =>
      clearInputs(c)
      c.io.rxMessages(0).valid.poke(true.B)
      c.io.rxMessages(0).payload.kind.poke(NocFlitType.Signal)
      c.io.rxMessages(0).payload.id.poke(0x12345.U)
      c.io.rxMessages(0).payload.offset.poke(0.U)
      c.io.rxMessages(0).payload.data.poke(0.U)

      c.io.dataMessages(0).valid.expect(false.B)
      c.io.signalEvents(0).valid.expect(false.B)
      c.clock.step()
      c.io.rxMessages(0).valid.poke(false.B)

      c.io.signalEvents(0).valid.expect(true.B)
      c.io.signalEvents(0).id.expect(0x12345.U)
      c.clock.step()
      c.io.signalEvents(0).valid.expect(false.B)
    }
  }
}

package flexpret.noc.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.FlexpretConfiguration
import flexpret.core.noc.{NoCCoreInterface, NocFlitType}

class NoCCoreInterfaceTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  implicit val conf: FlexpretConfiguration = FlexpretConfiguration.defaultCfg()

  private def clearInputs(c: NoCCoreInterface): Unit = {
    c.io.tx.valid.poke(false.B)
    c.io.tx.bits.targetDir.poke(0.U)
    c.io.tx.bits.payload.kind.poke(NocFlitType.Data)
    c.io.tx.bits.payload.id.poke(0.U)
    c.io.tx.bits.payload.offset.poke(0.U)
    c.io.tx.bits.payload.data.poke(0.U)

    for (i <- 0 until c.number_neighbor_nocs) {
      c.io.noc(i).enable.poke(false.B)
      c.io.noc(i).data_out_present.poke(false.B)
      c.io.noc(i).data_out_target_portal.poke(0.U)
      c.io.noc(i).data_out_portal_offset.poke(0.U)
      c.io.noc(i).data_out_flit_type.poke(NocFlitType.Data)
      c.io.noc(i).data_out.poke(0.U)
    }
  }

  "NoCCoreInterface" should "route and transmit generic Data messages" in {
    test(new NoCCoreInterface(coreX = 1, coreY = 1, gridWidth = 3, gridHeight = 3)) { c =>
      clearInputs(c)
      c.io.tx.valid.poke(true.B)
      c.io.tx.bits.targetDir.poke(1.U) // North
      c.io.tx.bits.payload.kind.poke(NocFlitType.Data)
      c.io.tx.bits.payload.id.poke(0x0005.U)
      c.io.tx.bits.payload.offset.poke(0x44.U)
      c.io.tx.bits.payload.data.poke(0xCAFEBABEL.U(32.W))
      c.io.tx.ready.expect(true.B)
      c.clock.step()
      c.io.tx.valid.poke(false.B)

      for (n <- 0 until 4) {
        val active = c.io.noc(n).data_in_valid.peek().litToBoolean
        active shouldBe (n == 2)
      }
      c.io.noc(2).data_in_request_target_core.expect(3.U)
      c.io.noc(2).data_in_target_portal.expect(0x0005.U)
      c.io.noc(2).data_in_portal_offset.expect(0x44.U)
      c.io.noc(2).data_in_flit_type.expect(NocFlitType.Data)
      c.io.noc(2).data_in.expect(0xCAFEBABEL.U(32.W))
    }
  }

  it should "route Signal messages identically without interpreting payload" in {
    test(new NoCCoreInterface(coreX = 1, coreY = 1, gridWidth = 3, gridHeight = 3)) { c =>
      clearInputs(c)
      c.io.tx.valid.poke(true.B)
      c.io.tx.bits.targetDir.poke(1.U)
      c.io.tx.bits.payload.kind.poke(NocFlitType.Signal)
      c.io.tx.bits.payload.id.poke(0x12345.U)
      c.io.tx.bits.payload.offset.poke(0.U)
      c.io.tx.bits.payload.data.poke(0.U)
      c.io.tx.ready.expect(true.B)
      c.clock.step()
      c.io.tx.valid.poke(false.B)

      c.io.noc(2).data_in_valid.expect(true.B)
      c.io.noc(2).data_in_flit_type.expect(NocFlitType.Signal)
      c.io.noc(2).data_in_target_portal.expect(0x12345.U)
      c.io.noc(2).data_in_portal_offset.expect(0.U)
      c.io.noc(2).data_in.expect(0.U)
    }
  }

  it should "preserve FIFO order across mixed message kinds" in {
    test(new NoCCoreInterface(coreX = 1, coreY = 1, gridWidth = 3, gridHeight = 3)) { c =>
      clearInputs(c)

      // Enqueue a Data message.
      c.io.tx.valid.poke(true.B)
      c.io.tx.bits.targetDir.poke(1.U)
      c.io.tx.bits.payload.kind.poke(NocFlitType.Data)
      c.io.tx.bits.payload.id.poke(0x11.U)
      c.io.tx.bits.payload.offset.poke(0x4.U)
      c.io.tx.bits.payload.data.poke(0xAAAA.U)
      c.clock.step()

      // Enqueue a Signal message behind it.
      c.io.tx.bits.payload.kind.poke(NocFlitType.Signal)
      c.io.tx.bits.payload.id.poke(0x22.U)
      c.io.tx.bits.payload.offset.poke(0.U)
      c.io.tx.bits.payload.data.poke(0.U)
      c.clock.step()
      c.io.tx.valid.poke(false.B)

      c.io.noc(2).data_in_valid.expect(true.B)
      c.io.noc(2).data_in_flit_type.expect(NocFlitType.Data)
      c.io.noc(2).data_in_target_portal.expect(0x11.U)

      // Grant and pop the first message.
      c.io.noc(2).enable.poke(true.B)
      c.clock.step()
      c.io.noc(2).enable.poke(false.B)

      c.io.noc(2).data_in_valid.expect(true.B)
      c.io.noc(2).data_in_flit_type.expect(NocFlitType.Signal)
      c.io.noc(2).data_in_target_portal.expect(0x22.U)
    }
  }

  it should "expose raw generic RX messages" in {
    test(new NoCCoreInterface(coreX = 1, coreY = 1, gridWidth = 3, gridHeight = 3)) { c =>
      clearInputs(c)
      c.io.noc(1).data_out_present.poke(true.B)
      c.io.noc(1).data_out_flit_type.poke(NocFlitType.Signal)
      c.io.noc(1).data_out_target_portal.poke(0x0ABCDEF.U)
      c.io.noc(1).data_out_portal_offset.poke(0.U)
      c.io.noc(1).data_out.poke(0.U)

      c.io.rx(1).valid.expect(true.B)
      c.io.rx(1).payload.kind.expect(NocFlitType.Signal)
      c.io.rx(1).payload.id.expect(0x0ABCDEF.U)
      c.io.rx(1).payload.offset.expect(0.U)
      c.io.rx(1).payload.data.expect(0.U)
    }
  }
}

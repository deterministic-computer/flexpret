package flexpret.noc.test

import flexpret.core.noc.MultiReadSyncMem
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MultiReadSyncMemTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  "MultiReadSyncMem" should "support independent concurrent reads on every port" in {
    test(new MultiReadSyncMem(UInt(16.W), depth = 16, numReadPorts = 3)) { c =>
      // Write two distinct entries first.
      c.io.write.enable.poke(true.B)
      c.io.write.addr.poke(3.U)
      c.io.write.data.poke(0x1234.U)
      c.clock.step()
      c.io.write.addr.poke(7.U)
      c.io.write.data.poke(0x5678.U)
      c.clock.step()
      c.io.write.enable.poke(false.B)

      // Read both addresses (and one address twice) in the same cycle.
      c.io.read(0).enable.poke(true.B)
      c.io.read(0).addr.poke(3.U)
      c.io.read(1).enable.poke(true.B)
      c.io.read(1).addr.poke(7.U)
      c.io.read(2).enable.poke(true.B)
      c.io.read(2).addr.poke(3.U)
      c.clock.step()

      c.io.read(0).data.expect(0x1234.U)
      c.io.read(1).data.expect(0x5678.U)
      c.io.read(2).data.expect(0x1234.U)
    }
  }

  it should "return newly written data for same-cycle read/write" in {
    test(new MultiReadSyncMem(UInt(16.W), depth = 16, numReadPorts = 2)) { c =>
      // Same-cycle write and read to the same address must return the new data.
      c.io.write.enable.poke(true.B)
      c.io.write.addr.poke(5.U)
      c.io.write.data.poke(0xABCD.U)
      c.io.read(0).enable.poke(true.B)
      c.io.read(0).addr.poke(5.U)
      c.io.read(1).enable.poke(true.B)
      c.io.read(1).addr.poke(5.U)
      c.clock.step()

      c.io.read(0).data.expect(0xABCD.U)
      c.io.read(1).data.expect(0xABCD.U)
    }
  }
}

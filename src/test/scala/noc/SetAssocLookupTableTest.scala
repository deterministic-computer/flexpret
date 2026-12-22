package flexpret.noc.test

import flexpret.core.noc.SetAssocLookupTable
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TestLookupValue extends Bundle {
  val data = UInt(16.W)
}

class SetAssocLookupTableTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def configWrite(
      c: SetAssocLookupTable[TestLookupValue],
      key: Int,
      value: Int,
      invalidate: Boolean = false
  ): Unit = {
    c.io.cfg.valid.poke(true.B)
    c.io.cfg.invalidate.poke(if (invalidate) true.B else false.B)
    c.io.cfg.key.poke(key.U)
    c.io.cfg.value.data.poke(value.U)
    c.io.cfg.ready.expect(true.B)
    c.clock.step()
    c.io.cfg.valid.poke(false.B)
    c.io.cfg.invalidate.poke(false.B)
    c.clock.step()
  }

  "SetAssocLookupTable" should "support insert, lookup, invalidate, and multiple ports" in {
    test(new SetAssocLookupTable(new TestLookupValue, numSets = 16, numWays = 2, keyWidth = 8, numLookupPorts = 2)) { c =>
      c.io.lookup(0).valid.poke(false.B)
      c.io.lookup(0).key.poke(0.U)
      c.io.lookup(1).valid.poke(false.B)
      c.io.lookup(1).key.poke(0.U)

      configWrite(c, key = 0x05, value = 0x1234)
      configWrite(c, key = 0x17, value = 0x5678)

      // Concurrent lookups on both ports.
      c.io.lookup(0).valid.poke(true.B)
      c.io.lookup(0).key.poke(0x05.U)
      c.io.lookup(1).valid.poke(true.B)
      c.io.lookup(1).key.poke(0x17.U)
      c.clock.step()
      c.io.lookup(0).valid.poke(false.B)
      c.io.lookup(1).valid.poke(false.B)

      c.io.lookup(0).validOut.expect(true.B)
      c.io.lookup(0).hit.expect(true.B)
      c.io.lookup(0).value.data.expect(0x1234.U)
      c.io.lookup(1).validOut.expect(true.B)
      c.io.lookup(1).hit.expect(true.B)
      c.io.lookup(1).value.data.expect(0x5678.U)

      // Invalidate one key.
      configWrite(c, key = 0x05, value = 0, invalidate = true)
      c.io.lookup(0).valid.poke(true.B)
      c.io.lookup(0).key.poke(0x05.U)
      c.clock.step()
      c.io.lookup(0).valid.poke(false.B)
      c.io.lookup(0).hit.expect(false.B)
    }
  }
}

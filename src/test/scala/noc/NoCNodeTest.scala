package flexpret.noc.test

import flexpret.noc.NoCNode
import flexpret.core.noc.NocFlitType

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Basic functional tests for the NoCNode.
  * The tests focus on routing correctness, grant arbitration and the one‑cycle latency model.
  */
class NoCNodeTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  // Helper to reset all core inputs to a known idle state.
  private def clearInputs(c: NoCNode, n: Int): Unit = {
    for (i <- 0 until n) {
      c.io.core(i).data_in_valid.poke(false.B)
      c.io.core(i).data_in_request_target_core.poke(0.U)
      c.io.core(i).data_in.poke(0.U)
      c.io.core(i).data_in_target_portal.poke(0.U)
      c.io.core(i).data_in_portal_offset.poke(0.U)
      c.io.core(i).data_in_flit_type.poke(NocFlitType.Data)
    }
  }

  // Construct a default configuration.
  private val conf = flexpret.core.FlexpretConfiguration.defaultCfg()

  "NoCNode" should "route a single request correctly" in {
    val n = 4
    test(new NoCNode(0.U, conf, n, 32)) { c =>
      for (src <- 0 until n; dst <- 0 until n) {
        clearInputs(c, n)
        // unique payloads per source
        val data     = (0xdead0000L + src).U(32.W)
        val portalId = (0x12345L + src).U(28.W)
        val offset   = (0x100L + src).U(16.W)
        c.io.core(src).data_in_valid.poke(true.B)
        c.io.core(src).data_in_request_target_core.poke(dst.U)
        c.io.core(src).data_in.poke(data)
        c.io.core(src).data_in_target_portal.poke(portalId)
        c.io.core(src).data_in_portal_offset.poke(offset)
        c.io.core(src).data_in_flit_type.poke(NocFlitType.Data)
        c.clock.step()
        // Only the source should be enabled.
        for (i <- 0 until n) {
          val en = c.io.core(i).enable.peek().litToBoolean
          en shouldBe (i == src)
        }
        // Only the destination should see data.
        for (j <- 0 until n) {
          val pres = c.io.core(j).data_out_present.peek().litToBoolean
          if (j == dst) {
            pres shouldBe true
            c.io.core(j).data_out.peek().litValue shouldBe data.litValue
            c.io.core(j).data_out_target_portal.peek().litValue shouldBe portalId.litValue
            c.io.core(j).data_out_portal_offset.peek().litValue shouldBe offset.litValue
            c.io.core(j).data_out_flit_type.peek().litValue shouldBe NocFlitType.Data.litValue
          } else {
            pres shouldBe false
          }
        }
      }
    }
  }

  it should "deliver all distinct requests in one cycle" in {
    val n = 4
    test(new NoCNode(0.U, conf, n, 32)) { c =>
      clearInputs(c, n)
      for (i <- 0 until n) {
        val data     = (0x1000L + i).U(32.W)
        val portalId = (0x2000L + i).U(28.W)
        val offset   = (0x10L + i).U(16.W)
        c.io.core(i).data_in_valid.poke(true.B)
        c.io.core(i).data_in_request_target_core.poke(i.U)
        c.io.core(i).data_in.poke(data)
        c.io.core(i).data_in_target_portal.poke(portalId)
        c.io.core(i).data_in_portal_offset.poke(offset)
        c.io.core(i).data_in_flit_type.poke(NocFlitType.Data)
      }
      c.clock.step()
      // Every core should receive its own data.
      for (i <- 0 until n) {
        c.io.core(i).data_out_present.peek().litToBoolean shouldBe true
        c.io.core(i).data_out.peek().litValue shouldBe ((0x1000L + i) & 0xffffffffL)
        c.io.core(i).data_out_target_portal.peek().litValue shouldBe (0x2000L + i)
        c.io.core(i).data_out_portal_offset.peek().litValue shouldBe (0x10L + i)
      }
    }
  }

  it should "fairly arbitrate many sources to the same target" in {
    val n = 4
    test(new NoCNode(0.U, conf, n, 32)) { c =>
      // All sources request target 0 with distinct payloads.
      val payloads = (0 until n).map(i => (0x5000L + i).U(32.W))
      val portals  = (0 until n).map(i => (0x6000L + i).U(28.W))
      val offsets  = (0 until n).map(i => (0x20L + i).U(16.W))
      // Run for n cycles, each cycle one winner should emerge.
      val seen = scala.collection.mutable.Set.empty[Int]
      for (_ <- 0 until n) {
        clearInputs(c, n)
        for (i <- 0 until n) {
          c.io.core(i).data_in_valid.poke(true.B)
          c.io.core(i).data_in_request_target_core.poke(0.U)
          c.io.core(i).data_in.poke(payloads(i))
          c.io.core(i).data_in_target_portal.poke(portals(i))
          c.io.core(i).data_in_portal_offset.poke(offsets(i))
          c.io.core(i).data_in_flit_type.poke(NocFlitType.Data)
        }
        c.clock.step()
        // Exactly one source enabled, one destination present.
        val enabled = (0 until n).filter(i => c.io.core(i).enable.peek().litToBoolean)
        enabled.size shouldBe 1
        val src = enabled.head
        seen += src
        // Destination should present the chosen payload.
        c.io.core(0).data_out_present.peek().litToBoolean shouldBe true
        c.io.core(0).data_out.peek().litValue shouldBe payloads(src).litValue
        c.io.core(0).data_out_target_portal.peek().litValue shouldBe portals(src).litValue
        c.io.core(0).data_out_portal_offset.peek().litValue shouldBe offsets(src).litValue
      }
      seen.size shouldBe n // Every source got a turn.
    }
  }

  it should "propagate signal flit metadata without interpreting it" in {
    val n = 4
    test(new NoCNode(0.U, conf, n, 32)) { c =>
      clearInputs(c, n)
      val signalId = 0x0ABCDEF.U(28.W)
      c.io.core(0).data_in_valid.poke(true.B)
      c.io.core(0).data_in_request_target_core.poke(2.U)
      c.io.core(0).data_in.poke(0.U)
      c.io.core(0).data_in_target_portal.poke(signalId)
      c.io.core(0).data_in_portal_offset.poke(0.U)
      c.io.core(0).data_in_flit_type.poke(NocFlitType.Signal)
      c.clock.step()
      c.io.core(2).data_out_present.expect(true.B)
      c.io.core(2).data_out_flit_type.expect(NocFlitType.Signal)
      c.io.core(2).data_out_target_portal.expect(signalId)
      c.io.core(2).data_out_portal_offset.expect(0.U)
      c.io.core(2).data_out.expect(0.U)
    }
  }

  it should "maintain consistency under random traffic" in {
    val n = 4
    val rnd = new scala.util.Random(1234)
    test(new NoCNode(0.U, conf, n, 32)) { c =>
      for (_ <- 0 until 30) { // limited cycles for speed
        clearInputs(c, n)
        // Random subset of sources generates traffic.
        for (i <- 0 until n if rnd.nextBoolean()) {
          val target   = rnd.nextInt(n)
          val data     = (rnd.nextInt() & 0xffffffffL).U(32.W)
          val portalId = (rnd.nextInt() & 0x0fffffff).U(28.W)
          val offset   = (rnd.nextInt() & 0xffff).U(16.W)
          c.io.core(i).data_in_valid.poke(true.B)
          c.io.core(i).data_in_request_target_core.poke(target.U)
          c.io.core(i).data_in.poke(data)
          c.io.core(i).data_in_target_portal.poke(portalId)
          c.io.core(i).data_in_portal_offset.poke(offset)
          c.io.core(i).data_in_flit_type.poke(NocFlitType.Data)
        }
        c.clock.step()
        // The number of enables must equal the number of destinations presenting data.
        val enCount = (0 until n).count(i => c.io.core(i).enable.peek().litToBoolean)
        val presCount = (0 until n).count(j => c.io.core(j).data_out_present.peek().litToBoolean)
        enCount shouldBe presCount
        // For each enabled source, its target should present the same payload.
        for (src <- 0 until n if c.io.core(src).enable.peek().litToBoolean) {
          val tgt = c.io.core(src).data_in_request_target_core.peek().litValue.toInt
          c.io.core(tgt).data_out.peek().litValue shouldBe c.io.core(src).data_in.peek().litValue
          c.io.core(tgt).data_out_target_portal.peek().litValue shouldBe c.io.core(src).data_in_target_portal.peek().litValue
          c.io.core(tgt).data_out_portal_offset.peek().litValue shouldBe c.io.core(src).data_in_portal_offset.peek().litValue
        }
      }
    }
  }
}

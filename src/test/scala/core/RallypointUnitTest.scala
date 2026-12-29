package flexpret.core.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.RallypointUnit

class RallypointUnitTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def clearInputs(c: RallypointUnit): Unit = {
    c.io.cfg.valid.poke(false.B)
    c.io.cfg.bits.id.poke(0.U)
    c.io.cfg.bits.initialCount.poke(0.U)
    for (p <- 0 until c.numSignalPorts) {
      c.io.signalIn(p).valid.poke(false.B)
      c.io.signalIn(p).id.poke(0.U)
    }
    c.io.awaitIn.valid.poke(false.B)
    c.io.awaitIn.thread.poke(0.U)
    c.io.awaitIn.id.poke(0.U)
  }

  private def configure(c: RallypointUnit, id: Int, initialCount: Int): Unit = {
    c.io.cfg.valid.poke(true.B)
    c.io.cfg.bits.id.poke(id.U)
    c.io.cfg.bits.initialCount.poke(initialCount.U)
    c.io.cfg.ready.expect(true.B)
    c.clock.step()
    c.io.cfg.valid.poke(false.B)
  }

  /** Issue an await, returning whether it blocks in that cycle. */
  private def await(c: RallypointUnit, thread: Int, id: Int): Boolean = {
    c.io.awaitIn.valid.poke(true.B)
    c.io.awaitIn.thread.poke(thread.U)
    c.io.awaitIn.id.poke(id.U)
    val blocked = c.io.awaitWillBlock.peek().litToBoolean
    c.clock.step()
    c.io.awaitIn.valid.poke(false.B)
    blocked
  }

  /** Pulse one signal arrival for one cycle. */
  private def pulseSignal(c: RallypointUnit, port: Int, id: Int): Unit = {
    c.io.signalIn(port).valid.poke(true.B)
    c.io.signalIn(port).id.poke(id.U)
    c.clock.step()
    c.io.signalIn(port).valid.poke(false.B)
  }

  private def defaultUnit(c: RallypointUnit): Unit = {
    clearInputs(c)
  }

  "RallypointUnit" should "consume a signal that arrived before await" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x123, initialCount = 0)

      pulseSignal(c, port = 0, id = 0x123)

      // Signal is already counted, so the await completes immediately.
      await(c, thread = 0, id = 0x123) shouldBe false
      // The counter is now empty, so the next await blocks.
      await(c, thread = 0, id = 0x123) shouldBe true
    }
  }

  it should "initialize a counter with a positive value" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x55, initialCount = 2)

      await(c, thread = 0, id = 0x55) shouldBe false
      await(c, thread = 0, id = 0x55) shouldBe false
      await(c, thread = 0, id = 0x55) shouldBe true

      // The blocked thread wakes on the next signal.
      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x55.U)
      c.io.wake(0).expect(true.B)
      c.io.wake(1).expect(false.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)
    }
  }

  it should "block on await and wake on a later signal" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x77, initialCount = 0)

      await(c, thread = 0, id = 0x77) shouldBe true
      c.io.blockedThreads(0).expect(true.B)
      c.io.blockedThreads(1).expect(false.B)

      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x77.U)
      c.io.wake(0).expect(true.B)
      c.io.wake(1).expect(false.B)
      c.io.wake(2).expect(false.B)
      c.io.wake(3).expect(false.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)
      c.io.blockedThreads(0).expect(false.B)

      // Woken waiter consumed the signal, so the counter is still zero.
      await(c, thread = 1, id = 0x77) shouldBe true

      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x77.U)
      c.io.wake(1).expect(true.B)
      c.io.wake(0).expect(false.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)
    }
  }

  it should "wake multiple waiters fairly" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x99, initialCount = 0)

      await(c, thread = 0, id = 0x99) shouldBe true
      await(c, thread = 1, id = 0x99) shouldBe true

      // First signal wakes thread 0.
      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x99.U)
      c.io.wake(0).expect(true.B)
      c.io.wake(1).expect(false.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)

      // Thread 0 waits again; the RR pointer now favors thread 1.
      await(c, thread = 0, id = 0x99) shouldBe true

      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x99.U)
      c.io.wake(1).expect(true.B)
      c.io.wake(0).expect(false.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)
    }
  }

  it should "accumulate multiple signals from multiple ports in one cycle" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x10, initialCount = 0)
      configure(c, id = 0x20, initialCount = 0)

      // Two signals for ID 0x10 and one for ID 0x20 in the same cycle.
      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x10.U)
      c.io.signalIn(1).valid.poke(true.B)
      c.io.signalIn(1).id.poke(0x10.U)
      c.io.signalIn(2).valid.poke(true.B)
      c.io.signalIn(2).id.poke(0x20.U)
      c.clock.step()
      for (p <- 0 until 3) c.io.signalIn(p).valid.poke(false.B)

      await(c, thread = 0, id = 0x20) shouldBe false
      await(c, thread = 0, id = 0x10) shouldBe false
      await(c, thread = 0, id = 0x10) shouldBe false
      await(c, thread = 0, id = 0x10) shouldBe true
    }
  }

  it should "satisfy await with a signal arriving in the same cycle" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x33, initialCount = 0)

      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x33.U)
      c.io.awaitIn.valid.poke(true.B)
      c.io.awaitIn.thread.poke(0.U)
      c.io.awaitIn.id.poke(0x33.U)

      c.io.awaitWillBlock.expect(false.B)
      c.io.wake(0).expect(false.B)
      c.io.blockedThreads(0).expect(false.B)
      c.clock.step()

      c.io.signalIn(0).valid.poke(false.B)
      c.io.awaitIn.valid.poke(false.B)

      // Signal was consumed by the immediate await.
      await(c, thread = 0, id = 0x33) shouldBe true
    }
  }

  it should "wake existing waiters before a new await in the same cycle" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x44, initialCount = 0)

      await(c, thread = 0, id = 0x44) shouldBe true

      // One signal arrives with a new await for thread 1.
      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x44.U)
      c.io.awaitIn.valid.poke(true.B)
      c.io.awaitIn.thread.poke(1.U)
      c.io.awaitIn.id.poke(0x44.U)

      c.io.wake(0).expect(true.B)
      c.io.wake(1).expect(false.B)
      c.io.awaitWillBlock.expect(true.B)
      c.clock.step()

      c.io.signalIn(0).valid.poke(false.B)
      c.io.awaitIn.valid.poke(false.B)

      // Thread 1 remains waiting and gets the next signal.
      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(0x44.U)
      c.io.wake(1).expect(true.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)
    }
  }

  it should "reinitialize an idle entry and reject reconfiguring an active waiter" in {
    test(new RallypointUnit(numThreads = 4, threadWidth = 2)) { c =>
      defaultUnit(c)
      configure(c, id = 0x66, initialCount = 0)
      pulseSignal(c, port = 0, id = 0x66)

      // Reinitialize existing idle entry to zero, discarding the old count.
      configure(c, id = 0x66, initialCount = 0)
      await(c, thread = 0, id = 0x66) shouldBe true

      // Reconfiguring while thread 0 waits must be rejected.
      c.io.cfg.valid.poke(true.B)
      c.io.cfg.bits.id.poke(0x66.U)
      c.io.cfg.bits.initialCount.poke(5.U)
      c.io.cfg.ready.expect(false.B)
      c.io.cfg.valid.poke(false.B)
    }
  }

  it should "expose debug diagnostics for table full and unconfigured IDs" in {
    test(new RallypointUnit(
      numThreads = 4,
      threadWidth = 2,
      numEntries = 2,
      debug = true
    )) { c =>
      defaultUnit(c)
      configure(c, id = 1, initialCount = 0)
      configure(c, id = 2, initialCount = 0)

      c.io.cfg.valid.poke(true.B)
      c.io.cfg.bits.id.poke(3.U)
      c.io.cfg.bits.initialCount.poke(0.U)
      c.io.cfg.ready.expect(false.B)
      c.io.tableFull.get.expect(true.B)
      c.clock.step()
      c.io.cfg.valid.poke(false.B)

      // Unconfigured ID: signal is ignored and flagged.
      c.io.signalIn(0).valid.poke(true.B)
      c.io.signalIn(0).id.poke(3.U)
      c.io.signalMiss.get.expect(true.B)
      c.io.wake(0).expect(false.B)
      c.clock.step()
      c.io.signalIn(0).valid.poke(false.B)

      // Unconfigured ID: await is flagged and does not block.
      c.io.awaitIn.valid.poke(true.B)
      c.io.awaitIn.thread.poke(0.U)
      c.io.awaitIn.id.poke(3.U)
      c.io.awaitMiss.get.expect(true.B)
      c.io.awaitWillBlock.expect(false.B)
      c.clock.step()
      c.io.awaitIn.valid.poke(false.B)
    }
  }

  it should "saturate the counter at its configured width" in {
    test(new RallypointUnit(
      numThreads = 4,
      threadWidth = 2,
      counterWidth = 2
    )) { c =>
      defaultUnit(c)
      configure(c, id = 0x7, initialCount = 1)

      // Initial count 1 plus three signals should saturate at 3 (2-bit max).
      pulseSignal(c, port = 0, id = 0x7)
      pulseSignal(c, port = 0, id = 0x7)
      pulseSignal(c, port = 0, id = 0x7)

      await(c, thread = 0, id = 0x7) shouldBe false
      await(c, thread = 0, id = 0x7) shouldBe false
      await(c, thread = 0, id = 0x7) shouldBe false
      await(c, thread = 0, id = 0x7) shouldBe true
    }
  }
}

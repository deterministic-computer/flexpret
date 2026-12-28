package flexpret.core.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import Core.Scheduler
import Core.FlexpretConstants.{SLOT_D, SLOT_T0, TMODE_SA}
import flexpret.core.FlexpretConfiguration

class SchedulerTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private def initScheduler(c: Scheduler, threads: Int): Unit = {
    for (i <- 0 until 8) {
      c.io.slots(i).poke(if (i < threads) SLOT_T0 else SLOT_D)
    }
    for (i <- 0 until threads) {
      c.io.thread_modes(i).poke(TMODE_SA)
      c.io.thread_blocked(i).poke(false.B)
    }
  }

  "Scheduler" should "skip blocked threads in round-robin mode without a bubble" in {
    val conf = FlexpretConfiguration.defaultCfg().copy(threads = 4, flex = false)
    test(new Scheduler()(conf)) { c =>
      initScheduler(c, 4)
      c.io.thread_blocked(0).poke(true.B)

      // Thread 0 is blocked: scheduler should immediately select thread 1.
      c.io.valid.expect(true.B)
      c.io.thread.expect(1.U)
      c.clock.step()

      // Next eligible threads continue in RR order.
      c.io.valid.expect(true.B)
      c.io.thread.expect(2.U)
      c.clock.step()
      c.io.thread.expect(3.U)
      c.clock.step()

      // Wrap around skipping the still-blocked thread 0.
      c.io.thread.expect(1.U)
    }
  }

  it should "skip blocked slot threads and fall back to another runnable thread" in {
    val conf = FlexpretConfiguration.defaultCfg().copy(threads = 4, flex = true)
    test(new Scheduler()(conf)) { c =>
      initScheduler(c, 4)
      c.io.thread_blocked(0).poke(true.B)

      c.io.valid.expect(true.B)
      c.io.thread.expect(1.U)
    }
  }
}

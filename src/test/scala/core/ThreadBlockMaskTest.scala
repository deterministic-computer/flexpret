package flexpret.core.test

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import flexpret.core.ThreadBlockMask

class ThreadBlockMaskTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  "ThreadBlockMask" should "OR NoC and rallypoint blocked masks" in {
    test(new ThreadBlockMask(numThreads = 4)) { c =>
      val noc = Seq(false, true, false, true)
      val rp  = Seq(false, false, true, true)
      for (i <- 0 until 4) {
        c.io.nocBlocked(i).poke(noc(i).B)
        c.io.rallypointBlocked(i).poke(rp(i).B)
      }

      c.io.threadBlocked(0).expect(false.B)
      c.io.threadBlocked(1).expect(true.B)
      c.io.threadBlocked(2).expect(true.B)
      c.io.threadBlocked(3).expect(true.B)
    }
  }
}

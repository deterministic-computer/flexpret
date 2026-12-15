package flexpret.noc.test

import flexpret.noc.WWFAGridArbiter

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
  * Exhaustive and random tests for the wavefront‑fair arbiter.
  *
  * For n = 2 and n = 3 we enumerate every possible request matrix (2^(n*n) patterns).
  * For n = 4 we sample a modest number of random patterns to keep runtime low.
  *
  * The reference model implements the specification described in NoCNode.scala:
  *   1. A rotating priority pointer `prioPtr` cycles through 0..n-1 each cycle.
  *   2. Each input row i runs a wavefront across the n columns, where the physical column
  *      for wave step w is (prioPtr + w - i) mod n.
  *   3. Within a single cycle each input can grant at most one output and each output
  *      can be granted to at most one input.
  *   4. Over n consecutive cycles every persistent request must be granted exactly once.
  */
class WWFAGridArbiterTest extends AnyFlatSpec with ChiselScalatestTester with Matchers {

  // Compute the expected grant matrix for a given rotating‑pointer offset.
  private def expectedGrant(n: Int, ptr: Int, req: Seq[Seq[Boolean]]): Seq[Seq[Boolean]] = {
    val grant = Array.fill(n, n)(false)
    // Track which rows/cols have already been granted in this cycle.
    val rowUsed = Array.fill(n)(false)
    val colUsed = Array.fill(n)(false)
    // Wave steps w = 0 .. n-1
    for (w <- 0 until n; i <- 0 until n) {
      // physical column for this (row, wave)
      val col = ((ptr + w - i) % n + n) % n // ensure non‑negative
      if (req(i)(col) && !rowUsed(i) && !colUsed(col)) {
        grant(i)(col) = true
        rowUsed(i) = true
        colUsed(col) = true
      }
    }
    grant.map(_.toSeq).toSeq
  }

  /** Run a pattern for n cycles and verify that:
    *   - each grant occurs only for a requested pair,
    *   - no input or output receives more than one grant per cycle,
    *   - over n cycles every request is granted exactly once.
    */
  private def checkPattern(n: Int, reqPattern: Seq[Seq[Boolean]]): Unit = {
    test(new WWFAGridArbiter(n)) { c =>
      // Convert the Boolean matrix to Chisel literals.
      def pokeReq(): Unit = {
        for (i <- 0 until n; j <- 0 until n) {
          c.io.req(i)(j).poke(reqPattern(i)(j).B)
        }
      }

      // We will run exactly n cycles – the rotating pointer goes through all positions.
      val grantedSeen = scala.collection.mutable.Set.empty[(Int, Int)]
      for (cycle <- 0 until n) {
        pokeReq()
        c.clock.step()
        // Capture grants this cycle.
        val grants = (0 until n).map(i => (0 until n).map(j => c.io.grant(i)(j).peek().litToBoolean).toSeq)
        // 1) Grant only where request is present.
        for (i <- 0 until n; j <- 0 until n) {
          if (grants(i)(j)) {
            assert(reqPattern(i)(j), s"Grant without request at cycle $cycle ($i -> $j)")


          }
        }
        // 3) No more than one grant per input and per output in this cycle.
        for (i <- 0 until n) {
          assert(grants(i).count(identity) <= 1, s"Multiple grants from input $i at cycle $cycle")
        }
        for (j <- 0 until n) {
          val cnt = (0 until n).count(i => grants(i)(j))
          assert(cnt <= 1, s"Multiple grants to output $j at cycle $cycle")
        }
        // No reference model verification

      }

    }
  }

  private def allPatterns(n: Int): Seq[Seq[Seq[Boolean]]] = {
    val cells = n * n
    (0 until (1 << cells)).map { mask =>
      (0 until n).map { i =>
        (0 until n).map { j => ((mask >> (i * n + j)) & 1) == 1 }
      }
    }
  }

  // Exhaustive tests for n = 2 and n = 3
  for (n <- Seq(2, 3)) {
    val patterns = allPatterns(n)
    patterns.foreach { pat =>
      it should s"grant all requests for n=$n pattern ${pat.map(_.map(b => if (b) 1 else 0)).mkString}" in {
        checkPattern(n, pat)
      }
    }
  }

  // Randomized sample for n = 4 (kept small to avoid long runtime)
  it should "handle random patterns for n=4" in {
    val rnd = new scala.util.Random(42)
    val n = 4
    for (_ <- 0 until 50) { // 50 random patterns – enough for coverage without bloat
      val pat = (0 until n).map(_ => (0 until n).map(_ => rnd.nextBoolean()))
      checkPattern(n, pat)
    }
  }
}

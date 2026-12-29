package flexpret.core.noc

import chisel3._
import chisel3.util._

/**
  * Ordered core-side TX preparation stage.
  *
  * Writes and signals enter through a single intent stream in program order.
  * Writes go through PortalUnit's one-cycle reverse lookup; signals are held in
  * the same stage for one cycle. Both branches therefore have equal latency and
  * share one ready/backpressure condition before entering the per-thread
  * forwarder.
  */
class NocTxPrepare(
    val threadWidth: Int,
    val addrWidth: Int = 32,
    val dataWidth: Int = 32,
    val idWidth: Int = PortalConfig.PortalIdWidth,
    val dirWidth: Int = PortalConfig.DirectionWidth,
    val queueDepth: Int = 4
) extends Module {
  require(threadWidth > 0, "threadWidth must be positive")
  require(queueDepth >= 2, "queueDepth must be at least 2")

  val io = IO(new Bundle {
    val intent = Flipped(Decoupled(new NocTxIntent(
      threadWidth,
      addrWidth,
      dataWidth,
      PortalConfig.RallypointIdWidth,
      dirWidth
    )))

    val portalLookupReq  = Output(Valid(new PortalTxLookupReq(PortalConfig.AddrWidth)))
    val portalLookupResp = Input(new PortalTxLookupResp(idWidth, PortalConfig.PortalOffsetWidth, dirWidth))

    val out = Decoupled(new NocTxCommand(threadWidth, idWidth, PortalConfig.PortalOffsetWidth, dataWidth, dirWidth))
  })

  val s1Valid      = RegInit(false.B)
  val s1ThreadId   = RegInit(0.U(threadWidth.W))
  val s1IsSignal   = RegInit(false.B)
  val s1Data       = RegInit(0.U(dataWidth.W))
  val s1Direction  = RegInit(0.U(dirWidth.W))
  val s1Rallypoint = RegInit(0.U(PortalConfig.RallypointIdWidth.W))

  val txQueue = Module(new CircularBuffer(
    new NocTxCommand(threadWidth, idWidth, PortalConfig.PortalOffsetWidth, dataWidth, dirWidth),
    depth = queueDepth
  ))

  val prepared = Wire(new NocTxCommand(
    threadWidth,
    idWidth,
    PortalConfig.PortalOffsetWidth,
    dataWidth,
    dirWidth
  ))
  prepared.threadId := s1ThreadId
  prepared.message.targetDir :=
    Mux(s1IsSignal, s1Direction, io.portalLookupResp.targetDir)
  prepared.message.payload.kind :=
    Mux(s1IsSignal, NocFlitType.Signal, NocFlitType.Data)
  prepared.message.payload.id :=
    Mux(s1IsSignal, s1Rallypoint, io.portalLookupResp.portalId)
  prepared.message.payload.offset :=
    Mux(s1IsSignal, 0.U, io.portalLookupResp.offset)
  prepared.message.payload.data :=
    Mux(s1IsSignal, 0.U, s1Data)

  val preparedValid = s1Valid && Mux(s1IsSignal, true.B, io.portalLookupResp.hit)

  txQueue.io.enq.valid := preparedValid
  txQueue.io.enq.bits  := prepared

  io.out.valid := txQueue.io.deq.valid
  io.out.bits  := txQueue.io.deq.bits
  txQueue.io.deq.ready := io.out.ready

  val advanceS1 = !s1Valid || !preparedValid || txQueue.io.enq.ready
  val occupied  = txQueue.io.count +& s1Valid.asUInt
  val hasSpace  = occupied < queueDepth.U

  io.intent.ready := advanceS1 && hasSpace
  val intentFire = io.intent.valid && io.intent.ready

  io.portalLookupReq.valid     := intentFire && !io.intent.bits.isSignal
  io.portalLookupReq.bits.addr := io.intent.bits.addr

  when(advanceS1) {
    s1Valid := intentFire
    when(intentFire) {
      s1ThreadId   := io.intent.bits.threadId
      s1IsSignal   := io.intent.bits.isSignal
      s1Data       := io.intent.bits.data
      s1Direction  := io.intent.bits.targetDir
      s1Rallypoint := io.intent.bits.rallypointId
    }
  }
}

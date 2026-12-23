package dotproduct

import chisel3._
import chisel3.util._
import DotProductUtils._

/*
 * Throughput-matched integer bit-serial dot products.
 *
 * The integer path unrolls bit planes to sustain one dot per cycle.
 * It uses AND, popcount and shifted partial sums as in BISMO.
 */
case class IntDotConfig(dimK: Int = 16, bitWidth: Int = 8, planeGroup: Int = 1) {
  require(isPow2(dimK), "dimK must be a power of 2")
  require(bitWidth > 0, "bitWidth must be positive")
  require(planeGroup > 0, "planeGroup must be positive")

  val accWidth: Int = math.max(32, 2 * bitWidth + log2Ceil(dimK + 1) + 1)
}

class IntDotInput(val config: IntDotConfig) extends Bundle {
  val vecA = Vec(config.dimK, UInt(config.bitWidth.W))
  val vecB = Vec(config.dimK, UInt(config.bitWidth.W))
  val c    = UInt(32.W)
}

class IntDotOutput extends Bundle {
  val result = UInt(32.W)
}

object IntDotMath {
  def bitPlaneTerm(vecA: Vec[UInt], vecB: Vec[UInt], aBit: Int, bBit: Int, width: Int): UInt = {
    val aPlane = VecInit(vecA.map(_(aBit))).asUInt
    val bPlane = VecInit(vecB.map(_(bBit))).asUInt
    val count  = PopCount(aPlane & bPlane)
    shiftToWidth(count, aBit + bBit, width)
  }

  def multiplyTerm(a: UInt, b: UInt, width: Int): UInt = {
    val product = a * b
    product.pad(width)(width - 1, 0)
  }

  def shiftToWidth(value: UInt, shift: Int, width: Int): UInt = {
    val shifted = value.pad(width) << shift
    shifted(width - 1, 0)
  }

  def sumUIntTerms(terms: Seq[UInt], width: Int): UInt = {
    if (terms.isEmpty) {
      0.U(width.W)
    } else {
      sumTree(terms.map(_.pad(width)(width - 1, 0)), width)
    }
  }

  private def sumTree(terms: Seq[UInt], width: Int): UInt = {
    if (terms.length == 1) {
      terms.head
    } else {
      val pairs = terms.grouped(2).map {
        case Seq(a, b) => (a + b)(width - 1, 0)
        case Seq(a)    => a
      }.toSeq
      sumTree(pairs, width)
    }
  }
}

class IntDotOutputPipe(config: IntDotConfig) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val inReady = Output(Bool())
    val sum     = Input(UInt(config.accWidth.W))
    val c       = Input(UInt(32.W))
    val out     = Decoupled(new IntDotOutput)
  })

  val raw     = io.sum + io.c.pad(config.accWidth)
  val sOut    = Wire(Decoupled(new IntDotOutput))
  val sOutReg = sOut.handshakePipeIf(true)

  io.inReady        := sOut.ready
  sOut.valid        := io.inValid
  sOut.bits.result  := raw(31, 0)
  io.out            <> sOutReg
}

class BP_INT_MUL(val config: IntDotConfig = IntDotConfig()) extends Module {
  override def desiredName = s"BP_INT_MUL_k${config.dimK}_w${config.bitWidth}"

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new IntDotInput(config)))
    val out = Decoupled(new IntDotOutput)
  })

  val products = (0 until config.dimK).map { index =>
    IntDotMath.multiplyTerm(io.in.bits.vecA(index), io.in.bits.vecB(index), config.accWidth)
  }
  val sum = IntDotMath.sumUIntTerms(products, config.accWidth)
  val outPipe = Module(new IntDotOutputPipe(config))

  io.in.ready       := outPipe.io.inReady
  outPipe.io.inValid := io.in.valid
  outPipe.io.sum      := sum
  outPipe.io.c        := io.in.bits.c
  io.out              <> outPipe.io.out
}

class BS_INT_BITPLANE(val config: IntDotConfig = IntDotConfig()) extends Module {
  override def desiredName = s"BS_INT_BITPLANE_k${config.dimK}_w${config.bitWidth}"

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new IntDotInput(config)))
    val out = Decoupled(new IntDotOutput)
  })

  val terms = for {
    aBit <- 0 until config.bitWidth
    bBit <- 0 until config.bitWidth
  } yield IntDotMath.bitPlaneTerm(io.in.bits.vecA, io.in.bits.vecB, aBit, bBit, config.accWidth)

  val outPipe = Module(new IntDotOutputPipe(config))
  io.in.ready        := outPipe.io.inReady
  outPipe.io.inValid := io.in.valid
  outPipe.io.sum     := IntDotMath.sumUIntTerms(terms, config.accWidth)
  outPipe.io.c       := io.in.bits.c
  io.out             <> outPipe.io.out
}

class BS_INT_HYBRID(val config: IntDotConfig = IntDotConfig(planeGroup = 2)) extends Module {
  override def desiredName = s"BS_INT_HYBRID_k${config.dimK}_w${config.bitWidth}_p${config.planeGroup}"

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new IntDotInput(config)))
    val out = Decoupled(new IntDotOutput)
  })

  val groupedTerms = for {
    aBit <- 0 until config.bitWidth
    bBase <- 0 until config.bitWidth by config.planeGroup
  } yield {
    val bRange = bBase until math.min(config.bitWidth, bBase + config.planeGroup)
    val terms = bRange.map { bBit =>
      IntDotMath.bitPlaneTerm(io.in.bits.vecA, io.in.bits.vecB, aBit, bBit, config.accWidth)
    }
    IntDotMath.sumUIntTerms(terms, config.accWidth)
  }

  val outPipe = Module(new IntDotOutputPipe(config))
  io.in.ready        := outPipe.io.inReady
  outPipe.io.inValid := io.in.valid
  outPipe.io.sum     := IntDotMath.sumUIntTerms(groupedTerms, config.accWidth)
  outPipe.io.c       := io.in.bits.c
  io.out             <> outPipe.io.out
}

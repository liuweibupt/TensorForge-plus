package dotproduct

import chisel3._
import chisel3.util._
import DotProductUtils._

/**
  * Arithmetic-payload slices for NVIDIA PTX `.kind::ti16` (S1Z4M11).
  *
  * TI16 is a signed integer encoding, not an E4M11 floating-point format.  A
  * legal word contains one sign bit, four zero bits, and eleven magnitude bits.
  * These tops expose one S32 dot-product result per cycle after one elastic
  * output register.  They intentionally exclude Ozaki decomposition, scaling,
  * CRT reconstruction, and a complete FP16 exponent-alignment datapath.
  */
object Ti16Const {
  val EncodedWidth: Int = 16
  val MagnitudeWidth: Int = 11
  val AccumulatorWidth: Int = 32
}

case class Ti16DotConfig(dimK: Int) {
  require(dimK >= 1, "TI16 dot product requires at least one lane")
  val tag: String = s"K$dimK"
}

class Ti16DotInput(val config: Ti16DotConfig) extends Bundle {
  val a = Vec(config.dimK, UInt(Ti16Const.EncodedWidth.W))
  val b = Vec(config.dimK, UInt(Ti16Const.EncodedWidth.W))
  val fp16Mode = Bool()
}

class Ti16DotResult extends Bundle {
  val value = SInt(Ti16Const.AccumulatorWidth.W)
  val encodingError = Bool()
}

class SignedMagnitudeTerm extends Bundle {
  val sign = Bool()
  val magnitude = UInt(Ti16Const.MagnitudeWidth.W)
  val invalid = Bool()
}

object Ti16Math {
  private val zeroMagnitude = 0.U(Ti16Const.MagnitudeWidth.W)

  def ti16Operand(code: UInt): SignedMagnitudeTerm = {
    val result = Wire(new SignedMagnitudeTerm)
    val invalid = code(14, 11).orR
    result.sign := code(15)
    result.magnitude := Mux(invalid, zeroMagnitude, code(10, 0))
    result.invalid := invalid
    result
  }

  def fp16MantissaOperand(code: UInt): SignedMagnitudeTerm = {
    val result = Wire(new SignedMagnitudeTerm)
    val exponent = code(14, 10)
    val special = exponent.andR
    val hidden = exponent.orR
    result.sign := code(15)
    result.magnitude := Mux(special, zeroMagnitude, Cat(hidden, code(9, 0)))
    result.invalid := special
    result
  }

  def signedMagnitudeProduct(a: SignedMagnitudeTerm, b: SignedMagnitudeTerm): SInt = {
    val magnitude = (a.magnitude * b.magnitude).zext
    Mux(a.invalid || b.invalid, 0.S, Mux(a.sign ^ b.sign, -magnitude, magnitude))
      .pad(Ti16Const.AccumulatorWidth)
  }

  def signedIntegerProduct(a: UInt, b: UInt, width: Int): SInt = {
    require(width >= 2 && width <= Ti16Const.EncodedWidth)
    val product = a(width - 1, 0).asSInt * b(width - 1, 0).asSInt
    product.pad(Ti16Const.AccumulatorWidth)
  }

  def reduceS32(terms: Seq[SInt]): SInt = {
    val wideSum = terms.reduce(_ +& _)
    val wideBits = wideSum.asUInt
    wideBits(Ti16Const.AccumulatorWidth - 1, 0).asSInt
  }

  def containsInvalid(terms: Seq[SignedMagnitudeTerm]): Bool = {
    terms.map(_.invalid).reduce(_ || _)
  }
}

abstract class Ti16DotTopBase(
    val config: Ti16DotConfig,
    val topName: String,
) extends Module {
  override def desiredName: String = topName
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Ti16DotInput(config)))
    val out = Decoupled(new Ti16DotResult)
  })

  protected def combinationalResult: Ti16DotResult

  private val raw = Wire(Decoupled(new Ti16DotResult))
  private val piped = raw.handshakePipeIf(true)
  io.in.ready := raw.ready
  raw.valid := io.in.valid
  raw.bits := combinationalResult
  io.out <> piped
}

class TI16_DOT(override val config: Ti16DotConfig)
    extends Ti16DotTopBase(config, s"TI16_DOT_${config.tag}") {
  override protected def combinationalResult = {
    val result = Wire(new Ti16DotResult)
    val aTerms = io.in.bits.a.map(Ti16Math.ti16Operand)
    val bTerms = io.in.bits.b.map(Ti16Math.ti16Operand)
    val products = aTerms.zip(bTerms).map { case (a, b) =>
      Ti16Math.signedMagnitudeProduct(a, b)
    }
    result.value := Ti16Math.reduceS32(products)
    result.encodingError := Ti16Math.containsInvalid(aTerms ++ bTerms)
    result
  }
}

class INT_RANGE_DOT(override val config: Ti16DotConfig)
    extends Ti16DotTopBase(config, s"INT12_RANGE_DOT_${config.tag}") {
  override protected def combinationalResult = {
    val result = Wire(new Ti16DotResult)
    val products = io.in.bits.a.zip(io.in.bits.b).map { case (a, b) =>
      Ti16Math.signedIntegerProduct(a, b, Ti16Const.MagnitudeWidth + 1)
    }
    result.value := Ti16Math.reduceS32(products)
    result.encodingError := false.B
    result
  }
}

class INT_WIDTH_DOT(override val config: Ti16DotConfig)
    extends Ti16DotTopBase(config, s"INT16_WIDTH_DOT_${config.tag}") {
  override protected def combinationalResult = {
    val result = Wire(new Ti16DotResult)
    val products = io.in.bits.a.zip(io.in.bits.b).map { case (a, b) =>
      Ti16Math.signedIntegerProduct(a, b, Ti16Const.EncodedWidth)
    }
    result.value := Ti16Math.reduceS32(products)
    result.encodingError := false.B
    result
  }
}

class FP16_MANT_DOT(override val config: Ti16DotConfig)
    extends Ti16DotTopBase(config, s"FP16_MANT_DOT_${config.tag}") {
  override protected def combinationalResult = {
    val result = Wire(new Ti16DotResult)
    val aTerms = io.in.bits.a.map(Ti16Math.fp16MantissaOperand)
    val bTerms = io.in.bits.b.map(Ti16Math.fp16MantissaOperand)
    val products = aTerms.zip(bTerms).map { case (a, b) =>
      Ti16Math.signedMagnitudeProduct(a, b)
    }
    result.value := Ti16Math.reduceS32(products)
    result.encodingError := Ti16Math.containsInvalid(aTerms ++ bTerms)
    result
  }
}

abstract class FP16_TI16_BINDING(
    override val config: Ti16DotConfig,
    binding: String,
) extends Ti16DotTopBase(config, s"FP16_TI16_${binding}_${config.tag}") {
  protected def dot(termsA: Seq[SignedMagnitudeTerm], termsB: Seq[SignedMagnitudeTerm]): SInt = {
    val products = termsA.zip(termsB).map { case (a, b) =>
      Ti16Math.signedMagnitudeProduct(a, b)
    }
    Ti16Math.reduceS32(products)
  }
}

class FP16_TI16_SHARED(override val config: Ti16DotConfig)
    extends FP16_TI16_BINDING(config, "SHARED") {
  override protected def combinationalResult = {
    val result = Wire(new Ti16DotResult)
    val ti16A = io.in.bits.a.map(Ti16Math.ti16Operand)
    val ti16B = io.in.bits.b.map(Ti16Math.ti16Operand)
    val fp16A = io.in.bits.a.map(Ti16Math.fp16MantissaOperand)
    val fp16B = io.in.bits.b.map(Ti16Math.fp16MantissaOperand)
    val selectedA = ti16A.zip(fp16A).map { case (ti, fp) => Mux(io.in.bits.fp16Mode, fp, ti) }
    val selectedB = ti16B.zip(fp16B).map { case (ti, fp) => Mux(io.in.bits.fp16Mode, fp, ti) }
    result.value := dot(selectedA, selectedB)
    result.encodingError := Ti16Math.containsInvalid(selectedA ++ selectedB)
    result
  }
}

class FP16_TI16_DEDICATED(override val config: Ti16DotConfig)
    extends FP16_TI16_BINDING(config, "DEDICATED") {
  override protected def combinationalResult = {
    val result = Wire(new Ti16DotResult)
    val ti16A = io.in.bits.a.map(Ti16Math.ti16Operand)
    val ti16B = io.in.bits.b.map(Ti16Math.ti16Operand)
    val fp16A = io.in.bits.a.map(Ti16Math.fp16MantissaOperand)
    val fp16B = io.in.bits.b.map(Ti16Math.fp16MantissaOperand)
    result.value := Mux(io.in.bits.fp16Mode, dot(fp16A, fp16B), dot(ti16A, ti16B))
    result.encodingError := Mux(
      io.in.bits.fp16Mode,
      Ti16Math.containsInvalid(fp16A ++ fp16B),
      Ti16Math.containsInvalid(ti16A ++ ti16B),
    )
    result
  }
}

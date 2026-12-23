package dotproduct

import chisel3._
import chisel3.util._
import DotProductUtils._

/**
  * Format-aligned front ends for the TensorForge+ Posit/FP/INT comparison.
  *
  * Every decoder emits the same exact fixed-point term contract:
  *
  *   value = (-1)^sign * significand / 2^7 * 2^scale.
  *
  * The significand need not be normalized.  This preserves IEEE-like
  * subnormal values and signed integers without format-specific downstream
  * logic.  Posit NaR and IEEE-like NaN/Inf share an explicit special flag;
  * signed INT has no special encoding.
  */
object CanonicalFormatConst {
  val SignificandWidth: Int = 8
  val ScaleWidth: Int = 9
  val ProductWidth: Int = 2 * SignificandWidth
  val ProductScaleWidth: Int = ScaleWidth + 1
}

case class FloatFormatConfig(nbits: Int, exponentBits: Int) {
  require(Set(6, 8).contains(nbits), "supported floating widths are six and eight")
  require(exponentBits >= 2 && exponentBits <= nbits - 2)

  val fractionBits: Int = nbits - exponentBits - 1
  val significandBits: Int = fractionBits + 1
  val tag: String = s"n${nbits}_e${exponentBits}_m${fractionBits}"
}

class CanonicalTerm extends Bundle {
  val sign = Bool()
  val scale = SInt(CanonicalFormatConst.ScaleWidth.W)
  val significand = UInt(CanonicalFormatConst.SignificandWidth.W)
  val isZero = Bool()
  val isSpecial = Bool()
}

class CanonicalTermPair extends Bundle {
  val a = new CanonicalTerm
  val b = new CanonicalTerm
}

class EncodedPairInput(val nbits: Int, val hasMode: Boolean = false) extends Bundle {
  val a = UInt(nbits.W)
  val b = UInt(nbits.W)
  val mode = if (hasMode) Some(UInt(2.W)) else None
}

class CanonicalProduct extends Bundle {
  val sign = Bool()
  val scale = SInt(CanonicalFormatConst.ProductScaleWidth.W)
  val significand = UInt(CanonicalFormatConst.ProductWidth.W)
  val isZero = Bool()
  val isSpecial = Bool()
}

object CanonicalFormatMode {
  val Posit: UInt = 0.U(2.W)
  val Float: UInt = 1.U(2.W)
  val Integer: UInt = 2.U(2.W)
}

object CanonicalTermMath {
  private val zeroScale = 0.S(CanonicalFormatConst.ScaleWidth.W)

  def fromPosit(decoded: PositDecoded): CanonicalTerm = {
    val term = Wire(new CanonicalTerm)
    val special = decoded.isZero || decoded.isNaR
    val padding = CanonicalFormatConst.SignificandWidth - decoded.config.fractionWidth

    term.sign := decoded.sign
    term.scale := Mux(special, zeroScale, decoded.scale.sextTo(CanonicalFormatConst.ScaleWidth))
    term.significand := Mux(special, 0.U, Cat(decoded.fraction, 0.U(padding.W)))
    term.isZero := decoded.isZero
    term.isSpecial := decoded.isNaR
    term
  }

  def fromFloat(code: UInt, config: FloatFormatConfig): CanonicalTerm = {
    val term = Wire(new CanonicalTerm)
    val raw = RawFloat(code, config.exponentBits, config.significandBits)
    val special = raw.isNaN || raw.isInf
    val inactive = raw.isZero || special
    val padding = CanonicalFormatConst.SignificandWidth - config.significandBits

    term.sign := raw.sign
    term.scale := Mux(inactive, zeroScale, raw.exp.sextTo(CanonicalFormatConst.ScaleWidth))
    term.significand := Mux(inactive, 0.U, Cat(raw.sig, 0.U(padding.W)))
    term.isZero := raw.isZero
    term.isSpecial := special
    term
  }

  def fromSignedInt(code: UInt, nbits: Int): CanonicalTerm = {
    val term = Wire(new CanonicalTerm)
    val sign = code(nbits - 1)
    val magnitude = Mux(sign, (~code + 1.U)(nbits - 1, 0), code)
    val isZero = !code.orR

    term.sign := sign
    term.scale := Mux(isZero, zeroScale, (CanonicalFormatConst.SignificandWidth - 1).S)
    term.significand := Mux(isZero, 0.U, magnitude.pad(CanonicalFormatConst.SignificandWidth))
    term.isZero := isZero
    term.isSpecial := false.B
    term
  }

  def invalid: CanonicalTerm = 0.U.asTypeOf(new CanonicalTerm)
}

class PositCanonicalDecoderCore(val config: PositDecodeConfig) extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(config.nbits.W))
    val out = Output(new CanonicalTerm)
  })

  val decoder = Module(new PositParallelDecoderCore(config))
  decoder.io.in := io.in
  io.out := CanonicalTermMath.fromPosit(decoder.io.out)
}

class FloatCanonicalDecoderCore(val config: FloatFormatConfig) extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(config.nbits.W))
    val out = Output(new CanonicalTerm)
  })

  io.out := CanonicalTermMath.fromFloat(io.in, config)
}

class IntCanonicalDecoderCore(val nbits: Int) extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(nbits.W))
    val out = Output(new CanonicalTerm)
  })

  io.out := CanonicalTermMath.fromSignedInt(io.in, nbits)
}

object CanonicalPipes {
  def term(in: DecoupledIO[UInt], decoded: CanonicalTerm): DecoupledIO[CanonicalTerm] = {
    val raw = Wire(Decoupled(new CanonicalTerm))
    val piped = raw.handshakePipeIf(true)
    in.ready := raw.ready
    raw.valid := in.valid
    raw.bits := decoded
    piped
  }

  def product(
      in: DecoupledIO[EncodedPairInput],
      decoded: CanonicalProduct,
  ): DecoupledIO[CanonicalProduct] = {
    val raw = Wire(Decoupled(new CanonicalProduct))
    val piped = raw.handshakePipeIf(true)
    in.ready := raw.ready
    raw.valid := in.valid
    raw.bits := decoded
    piped
  }

  def multiply(
      in: DecoupledIO[CanonicalTermPair],
      productBits: CanonicalProduct,
  ): DecoupledIO[CanonicalProduct] = {
    val raw = Wire(Decoupled(new CanonicalProduct))
    val piped = raw.handshakePipeIf(true)
    in.ready := raw.ready
    raw.valid := in.valid
    raw.bits := productBits
    piped
  }
}

object CanonicalProductMath {
  def multiply(a: CanonicalTerm, b: CanonicalTerm): CanonicalProduct = {
    val product = Wire(new CanonicalProduct)
    val special = a.isSpecial || b.isSpecial
    val zero = !special && (a.isZero || b.isZero)
    val inactive = special || zero

    product.sign := a.sign ^ b.sign
    product.scale := Mux(inactive, 0.S, a.scale +& b.scale)
    product.significand := Mux(inactive, 0.U, a.significand * b.significand)
    product.isZero := zero
    product.isSpecial := special
    product
  }

  def invalid: CanonicalProduct = 0.U.asTypeOf(new CanonicalProduct)
}

class CANON_DEC_POSIT(val config: PositDecodeConfig = PositDecodeConfig()) extends Module {
  override def desiredName = s"CANON_DEC_POSIT_n${config.nbits}_es${config.es}"
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(config.nbits.W)))
    val out = Decoupled(new CanonicalTerm)
  })
  val core = Module(new PositCanonicalDecoderCore(config))
  core.io.in := io.in.bits
  io.out <> CanonicalPipes.term(io.in, core.io.out)
}

class CANON_DEC_FP(val config: FloatFormatConfig) extends Module {
  override def desiredName = s"CANON_DEC_FP_${config.tag}"
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(config.nbits.W)))
    val out = Decoupled(new CanonicalTerm)
  })
  val core = Module(new FloatCanonicalDecoderCore(config))
  core.io.in := io.in.bits
  io.out <> CanonicalPipes.term(io.in, core.io.out)
}

class CANON_DEC_INT(val nbits: Int) extends Module {
  override def desiredName = s"CANON_DEC_INT_n${nbits}"
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(nbits.W)))
    val out = Decoupled(new CanonicalTerm)
  })
  val core = Module(new IntCanonicalDecoderCore(nbits))
  core.io.in := io.in.bits
  io.out <> CanonicalPipes.term(io.in, core.io.out)
}

class CANON_MUL extends Module {
  override def desiredName = s"CANON_MUL_s${CanonicalFormatConst.SignificandWidth}"
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CanonicalTermPair))
    val out = Decoupled(new CanonicalProduct)
  })
  io.out <> CanonicalPipes.multiply(
    io.in,
    CanonicalProductMath.multiply(io.in.bits.a, io.in.bits.b),
  )
}

object CanonicalProductCores {
  def positPair(input: EncodedPairInput, config: PositDecodeConfig): CanonicalTermPair = {
    val pair = Wire(new CanonicalTermPair)
    val a = Module(new PositCanonicalDecoderCore(config))
    val b = Module(new PositCanonicalDecoderCore(config))
    a.io.in := input.a
    b.io.in := input.b
    pair.a := a.io.out
    pair.b := b.io.out
    pair
  }

  def floatPair(input: EncodedPairInput, config: FloatFormatConfig): CanonicalTermPair = {
    val pair = Wire(new CanonicalTermPair)
    val a = Module(new FloatCanonicalDecoderCore(config))
    val b = Module(new FloatCanonicalDecoderCore(config))
    a.io.in := input.a
    b.io.in := input.b
    pair.a := a.io.out
    pair.b := b.io.out
    pair
  }

  def intPair(input: EncodedPairInput, nbits: Int): CanonicalTermPair = {
    val pair = Wire(new CanonicalTermPair)
    val a = Module(new IntCanonicalDecoderCore(nbits))
    val b = Module(new IntCanonicalDecoderCore(nbits))
    a.io.in := input.a
    b.io.in := input.b
    pair.a := a.io.out
    pair.b := b.io.out
    pair
  }
}

abstract class CanonicalEncodedProduct(val nbits: Int, val topName: String) extends Module {
  override def desiredName = topName
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new EncodedPairInput(nbits)))
    val out = Decoupled(new CanonicalProduct)
  })
  def decodedPair: CanonicalTermPair
  private val pair = decodedPair
  io.out <> CanonicalPipes.product(
    io.in,
    CanonicalProductMath.multiply(pair.a, pair.b),
  )
}

class CANON_PRODUCT_POSIT(val config: PositDecodeConfig = PositDecodeConfig())
    extends CanonicalEncodedProduct(
      config.nbits,
      s"CANON_PRODUCT_POSIT_n${config.nbits}_es${config.es}",
    ) {
  override def decodedPair = CanonicalProductCores.positPair(io.in.bits, config)
}

class CANON_PRODUCT_FP(val config: FloatFormatConfig)
    extends CanonicalEncodedProduct(config.nbits, s"CANON_PRODUCT_FP_${config.tag}") {
  override def decodedPair = CanonicalProductCores.floatPair(io.in.bits, config)
}

class CANON_PRODUCT_INT(override val nbits: Int)
    extends CanonicalEncodedProduct(nbits, s"CANON_PRODUCT_INT_n${nbits}") {
  override def decodedPair = CanonicalProductCores.intPair(io.in.bits, nbits)
}

abstract class CANON_PRODUCT_BINDING(
    val floatConfig: FloatFormatConfig,
    val positEs: Int,
    val bindingName: String,
) extends Module {
  private val nbits = floatConfig.nbits
  override def desiredName = s"CANON_PRODUCT_${bindingName}_${floatConfig.tag}_es${positEs}"
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new EncodedPairInput(nbits, hasMode = true)))
    val out = Decoupled(new CanonicalProduct)
    val modeError = Output(Bool())
  })

  protected val positPair = CanonicalProductCores.positPair(
    io.in.bits,
    PositDecodeConfig(nbits, positEs),
  )
  protected val floatPair = CanonicalProductCores.floatPair(io.in.bits, floatConfig)
  protected val intPair = CanonicalProductCores.intPair(io.in.bits, nbits)

  protected def selectedProduct: CanonicalProduct
  io.modeError := io.in.bits.mode.get > CanonicalFormatMode.Integer
  io.out <> CanonicalPipes.product(io.in, selectedProduct)
}

class CANON_PRODUCT_SHARED(
    override val floatConfig: FloatFormatConfig,
    override val positEs: Int = 1,
) extends CANON_PRODUCT_BINDING(floatConfig, positEs, "SHARED") {
  override protected def selectedProduct = {
    val a = MuxLookup(io.in.bits.mode.get, CanonicalTermMath.invalid)(Seq(
      CanonicalFormatMode.Posit -> positPair.a,
      CanonicalFormatMode.Float -> floatPair.a,
      CanonicalFormatMode.Integer -> intPair.a,
    ))
    val b = MuxLookup(io.in.bits.mode.get, CanonicalTermMath.invalid)(Seq(
      CanonicalFormatMode.Posit -> positPair.b,
      CanonicalFormatMode.Float -> floatPair.b,
      CanonicalFormatMode.Integer -> intPair.b,
    ))
    CanonicalProductMath.multiply(a, b)
  }
}

class CANON_PRODUCT_DEDICATED(
    override val floatConfig: FloatFormatConfig,
    override val positEs: Int = 1,
) extends CANON_PRODUCT_BINDING(floatConfig, positEs, "DEDICATED") {
  override protected def selectedProduct = MuxLookup(
    io.in.bits.mode.get,
    CanonicalProductMath.invalid,
  )(Seq(
    CanonicalFormatMode.Posit -> CanonicalProductMath.multiply(positPair.a, positPair.b),
    CanonicalFormatMode.Float -> CanonicalProductMath.multiply(floatPair.a, floatPair.b),
    CanonicalFormatMode.Integer -> CanonicalProductMath.multiply(intPair.a, intPair.b),
  ))
}

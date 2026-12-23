package dotproduct

import chisel3._
import chisel3.simulator.EphemeralSimulator._

case class ExpectedCanonicalTerm(
    sign: Boolean,
    scale: Int,
    significand: BigInt,
    isZero: Boolean,
    isSpecial: Boolean,
)

case class ExpectedCanonicalProduct(
    sign: Boolean,
    scale: Int,
    significand: BigInt,
    isZero: Boolean,
    isSpecial: Boolean,
)

object CanonicalFormatReference {
  private val significandWidth = CanonicalFormatConst.SignificandWidth

  def posit(code: Int, config: PositDecodeConfig): ExpectedCanonicalTerm = {
    val decoded = PositReference.decodeStandard(code, config)
    val padding = significandWidth - config.fractionWidth
    ExpectedCanonicalTerm(
      decoded.sign,
      decoded.scale,
      decoded.fraction << padding,
      decoded.isZero,
      decoded.isNaR,
    )
  }

  def floating(code: Int, config: FloatFormatConfig): ExpectedCanonicalTerm = {
    val fractionMask = (1 << config.fractionBits) - 1
    val exponentMask = (1 << config.exponentBits) - 1
    val fraction = code & fractionMask
    val exponent = (code >> config.fractionBits) & exponentMask
    val sign = ((code >> (config.nbits - 1)) & 1) != 0
    val isZero = exponent == 0 && fraction == 0
    val isSpecial = exponent == exponentMask
    val inactive = isZero || isSpecial
    val bias = (1 << (config.exponentBits - 1)) - 1
    val scale = if (inactive) 0 else if (exponent == 0) 1 - bias else exponent - bias
    val hidden = if (exponent == 0) 0 else 1 << config.fractionBits
    val padding = significandWidth - config.significandBits
    val significand = if (inactive) 0 else (hidden | fraction) << padding
    ExpectedCanonicalTerm(sign, scale, significand, isZero, isSpecial)
  }

  def integer(code: Int, nbits: Int): ExpectedCanonicalTerm = {
    val mask = (1 << nbits) - 1
    val signMask = 1 << (nbits - 1)
    val sign = (code & signMask) != 0
    val magnitude = if (sign) (-code) & mask else code
    val isZero = code == 0
    ExpectedCanonicalTerm(
      sign,
      if (isZero) 0 else significandWidth - 1,
      if (isZero) 0 else magnitude,
      isZero,
      isSpecial = false,
    )
  }

  def product(a: ExpectedCanonicalTerm, b: ExpectedCanonicalTerm): ExpectedCanonicalProduct = {
    val special = a.isSpecial || b.isSpecial
    val zero = !special && (a.isZero || b.isZero)
    val inactive = special || zero
    ExpectedCanonicalProduct(
      a.sign ^ b.sign,
      if (inactive) 0 else a.scale + b.scale,
      if (inactive) 0 else a.significand * b.significand,
      zero,
      special,
    )
  }
}

class CanonicalDecodeVerificationHarness(val floatConfig: FloatFormatConfig) extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(floatConfig.nbits.W))
    val posit = Output(new CanonicalTerm)
    val floating = Output(new CanonicalTerm)
    val integer = Output(new CanonicalTerm)
  })

  private val posit = Module(new PositCanonicalDecoderCore(PositDecodeConfig(floatConfig.nbits, 1)))
  private val floating = Module(new FloatCanonicalDecoderCore(floatConfig))
  private val integer = Module(new IntCanonicalDecoderCore(floatConfig.nbits))
  posit.io.in := io.in
  floating.io.in := io.in
  integer.io.in := io.in
  io.posit := posit.io.out
  io.floating := floating.io.out
  io.integer := integer.io.out
}

object CanonicalFormatVerification extends App {
  private val formats = Seq(
    FloatFormatConfig(nbits = 6, exponentBits = 2),
    FloatFormatConfig(nbits = 6, exponentBits = 3),
    FloatFormatConfig(nbits = 8, exponentBits = 4),
    FloatFormatConfig(nbits = 8, exponentBits = 5),
  )

  private def reset(dut: Module): Unit = {
    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def checkTerm(
      actual: CanonicalTerm,
      expected: ExpectedCanonicalTerm,
      context: String,
  ): Unit = {
    actual.sign.expect(expected.sign.B, context)
    actual.scale.expect(expected.scale, context)
    actual.significand.expect(expected.significand, context)
    actual.isZero.expect(expected.isZero.B, context)
    actual.isSpecial.expect(expected.isSpecial.B, context)
  }

  private def checkProduct(
      actual: CanonicalProduct,
      expected: ExpectedCanonicalProduct,
      context: String,
  ): Unit = {
    actual.sign.expect(expected.sign.B, context)
    actual.scale.expect(expected.scale, context)
    actual.significand.expect(expected.significand, context)
    actual.isZero.expect(expected.isZero.B, context)
    actual.isSpecial.expect(expected.isSpecial.B, context)
  }

  private def verifyDecoders(config: FloatFormatConfig): Unit = {
    simulate(new CanonicalDecodeVerificationHarness(config)) { dut =>
      reset(dut)
      for (code <- 0 until (1 << config.nbits)) {
        val prefix = s"decode ${config.tag} code=0x${code.toHexString}"
        dut.io.in.poke(code.U)
        dut.clock.step()
        checkTerm(
          dut.io.posit,
          CanonicalFormatReference.posit(code, PositDecodeConfig(config.nbits, 1)),
          s"$prefix posit",
        )
        checkTerm(dut.io.floating, CanonicalFormatReference.floating(code, config), s"$prefix fp")
        checkTerm(dut.io.integer, CanonicalFormatReference.integer(code, config.nbits), s"$prefix int")
      }
    }
  }

  private def productVectors(nbits: Int): Seq[(Int, Int)] = {
    val count = 1 << nbits
    if (nbits == 4) {
      return for { a <- 0 until count; b <- 0 until count } yield (a, b)
    }
    val sign = 1 << (nbits - 1)
    val edges = Seq(0, 1, 2, sign - 1, sign, sign + 1, count - 2, count - 1)
    (for {
      a <- 0 until count
      b <- (edges :+ ((a * 73 + 19) & (count - 1))).distinct
    } yield (a, b)).distinct
  }

  private def expectedTerms(
      mode: Int,
      a: Int,
      b: Int,
      config: FloatFormatConfig,
  ): (ExpectedCanonicalTerm, ExpectedCanonicalTerm) = mode match {
    case 0 => (
      CanonicalFormatReference.posit(a, PositDecodeConfig(config.nbits, 1)),
      CanonicalFormatReference.posit(b, PositDecodeConfig(config.nbits, 1)),
    )
    case 1 => (
      CanonicalFormatReference.floating(a, config),
      CanonicalFormatReference.floating(b, config),
    )
    case 2 => (
      CanonicalFormatReference.integer(a, config.nbits),
      CanonicalFormatReference.integer(b, config.nbits),
    )
  }

  private def verifyBinding(
      dut: CANON_PRODUCT_BINDING,
      config: FloatFormatConfig,
      binding: String,
  ): Unit = {
    reset(dut)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    for {
      mode <- 0 to 2
      (a, b) <- productVectors(config.nbits)
    } {
      val context = s"$binding ${config.tag} mode=$mode a=$a b=$b"
      val terms = expectedTerms(mode, a, b, config)
      dut.io.in.bits.a.poke(a.U)
      dut.io.in.bits.b.poke(b.U)
      dut.io.in.bits.mode.get.poke(mode.U)
      dut.io.modeError.expect(false.B, context)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B, context)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B, context)
      checkProduct(dut.io.out.bits, CanonicalFormatReference.product(terms._1, terms._2), context)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
    dut.io.in.bits.a.poke(0.U)
    dut.io.in.bits.b.poke(0.U)
    dut.io.in.bits.mode.get.poke(3.U)
    dut.io.in.valid.poke(true.B)
    dut.io.modeError.expect(true.B, s"$binding ${config.tag} illegal mode")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.io.out.valid.expect(true.B)
    checkProduct(
      dut.io.out.bits,
      ExpectedCanonicalProduct(false, 0, 0, isZero = false, isSpecial = false),
      s"$binding ${config.tag} illegal payload",
    )
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
  }

  private def verifyProducts(config: FloatFormatConfig): Unit = {
    simulate(new CANON_PRODUCT_SHARED(config)) { dut =>
      verifyBinding(dut, config, "shared")
    }
    simulate(new CANON_PRODUCT_DEDICATED(config)) { dut =>
      verifyBinding(dut, config, "dedicated")
    }
  }

  formats.foreach { config =>
    verifyDecoders(config)
    verifyProducts(config)
  }
  println("Canonical Posit/FP/INT verification passed for 6/8-bit formats")
}

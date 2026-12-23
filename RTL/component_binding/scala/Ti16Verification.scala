package dotproduct

import chisel3._
import chisel3.simulator.EphemeralSimulator._

case class Ti16OperandVectors(a: Seq[Int], b: Seq[Int])

case class Ti16VerificationCase(
    vectors: Ti16OperandVectors,
    fp16Mode: Boolean,
    format: String,
)

case class ExpectedTi16Dot(value: BigInt, encodingError: Boolean)

object Ti16Reference {
  private val magnitudeMask = (1 << Ti16Const.MagnitudeWidth) - 1
  private val accumulatorModulus = BigInt(1) << Ti16Const.AccumulatorWidth
  private val accumulatorSign = BigInt(1) << (Ti16Const.AccumulatorWidth - 1)

  private def signed(code: Int, width: Int): BigInt = {
    val modulus = BigInt(1) << width
    val raw = BigInt(code) & (modulus - 1)
    if (raw.testBit(width - 1)) raw - modulus else raw
  }

  private def ti16(code: Int): (BigInt, Boolean) = {
    val invalid = ((code >>> 11) & 0xf) != 0
    val magnitude = BigInt(code & magnitudeMask)
    val value = if ((code & 0x8000) != 0) -magnitude else magnitude
    (if (invalid) BigInt(0) else value, invalid)
  }

  private def fp16Mantissa(code: Int): (BigInt, Boolean) = {
    val exponent = (code >>> 10) & 0x1f
    val special = exponent == 0x1f
    val magnitude = BigInt((if (exponent == 0) 0 else 1 << 10) | (code & 0x3ff))
    val value = if ((code & 0x8000) != 0) -magnitude else magnitude
    (if (special) BigInt(0) else value, special)
  }

  private def wrapS32(value: BigInt): BigInt = {
    val raw = value & (accumulatorModulus - 1)
    if (raw >= accumulatorSign) raw - accumulatorModulus else raw
  }

  def dot(testCase: Ti16VerificationCase): ExpectedTi16Dot = {
    val decoded = testCase.vectors.a.zip(testCase.vectors.b).map { case (a, b) =>
      val operands = testCase.format match {
        case "ti16" => (ti16(a), ti16(b))
        case "fp16_mantissa" => (fp16Mantissa(a), fp16Mantissa(b))
        case "int12" => ((signed(a, 12), false), (signed(b, 12), false))
        case "int16" => ((signed(a, 16), false), (signed(b, 16), false))
      }
      val ((aValue, aError), (bValue, bError)) = operands
      (aValue * bValue, aError || bError)
    }
    ExpectedTi16Dot(
      wrapS32(decoded.map(_._1).sum),
      decoded.exists(_._2),
    )
  }
}

object Ti16Verification extends App {
  private val config = Ti16DotConfig(dimK = 8)

  private def reset(dut: Ti16DotTopBase): Unit = {
    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def checkCase(dut: Ti16DotTopBase, testCase: Ti16VerificationCase): Unit = {
    val expected = Ti16Reference.dot(testCase)
    for (index <- 0 until config.dimK) {
      dut.io.in.bits.a(index).poke(testCase.vectors.a(index).U)
      dut.io.in.bits.b(index).poke(testCase.vectors.b(index).U)
    }
    dut.io.in.bits.fp16Mode.poke(testCase.fp16Mode.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.io.out.valid.expect(true.B)
    dut.io.out.bits.value.expect(expected.value.S)
    dut.io.out.bits.encodingError.expect(expected.encodingError.B)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
  }

  private def verifyTop(dut: Ti16DotTopBase, cases: Seq[Ti16VerificationCase]): Unit = {
    reset(dut)
    cases.foreach(checkCase(dut, _))
  }

  private def repeated(values: Seq[Int]): Seq[Int] = {
    Seq.tabulate(config.dimK)(index => values(index % values.length))
  }

  private def vectors(a: Seq[Int], b: Seq[Int]): Ti16OperandVectors = {
    Ti16OperandVectors(repeated(a), repeated(b))
  }

  private val ti16Cases = Seq(
    Ti16VerificationCase(vectors(Seq(0), Seq(0)), fp16Mode = false, format = "ti16"),
    Ti16VerificationCase(
      vectors(Seq(0x07ff, 0x87ff, 1, 0x8001), Seq(0x07ff, 1, 0x8001, 0x87ff)),
      fp16Mode = false,
      format = "ti16",
    ),
    Ti16VerificationCase(vectors(Seq(0x0801), Seq(1)), fp16Mode = false, format = "ti16"),
  )
  private val fp16Cases = Seq(
    Ti16VerificationCase(vectors(Seq(0, 1, 0x3c00, 0xbc00), Seq(0x3c00)), true, "fp16_mantissa"),
    Ti16VerificationCase(vectors(Seq(0x7c00), Seq(0x3c00)), true, "fp16_mantissa"),
  )
  private val int12Cases = Seq(
    Ti16VerificationCase(vectors(Seq(0, 0x07ff, 0x0800, 0x0fff), Seq(1, 0x0fff)), false, "int12"),
  )
  private val int16Cases = Seq(
    Ti16VerificationCase(vectors(Seq(0, 0x7fff, 0x8000, 0xffff), Seq(1, 0xffff)), false, "int16"),
  )

  simulate(new TI16_DOT(config))(verifyTop(_, ti16Cases))
  simulate(new INT_RANGE_DOT(config))(verifyTop(_, int12Cases))
  simulate(new INT_WIDTH_DOT(config))(verifyTop(_, int16Cases))
  simulate(new FP16_MANT_DOT(config))(verifyTop(_, fp16Cases))
  simulate(new FP16_TI16_SHARED(config))(verifyTop(_, ti16Cases ++ fp16Cases))
  simulate(new FP16_TI16_DEDICATED(config))(verifyTop(_, ti16Cases ++ fp16Cases))
  println("TI16 S1Z4M11 and FP16-mantissa binding verification passed")
}

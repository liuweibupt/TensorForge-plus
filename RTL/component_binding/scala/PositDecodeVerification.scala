package dotproduct

import chisel3._
import chisel3.simulator.EphemeralSimulator._

case class ExpectedPosit(
    sign: Boolean,
    scale: Int,
    fraction: BigInt,
    isZero: Boolean,
    isNaR: Boolean,
)

object PositReference {
  def decodeStandard(code: Int, config: PositDecodeConfig): ExpectedPosit = {
    val signMask = 1 << (config.nbits - 1)
    val wordMask = (1 << config.nbits) - 1
    val sign = (code & signMask) != 0
    val isZero = code == 0
    val isNaR = code == signMask
    if (isZero || isNaR) {
      return ExpectedPosit(sign, 0, 0, isZero, isNaR)
    }

    val magnitude = if (sign) (-code) & wordMask else code
    decodeMagnitude(sign, magnitude, config)
  }

  def toSerialSignMagnitude(code: Int, config: PositDecodeConfig): Int = {
    val signMask = 1 << (config.nbits - 1)
    val wordMask = (1 << config.nbits) - 1
    if ((code & signMask) == 0) code else signMask | ((-code) & wordMask & (signMask - 1))
  }

  private def decodeMagnitude(
      sign: Boolean,
      magnitude: Int,
      config: PositDecodeConfig,
  ): ExpectedPosit = {
    val bits = (config.nbits - 2 to 0 by -1).map(index => (magnitude >> index) & 1)
    val regimeBit = bits.head
    val runLength = bits.takeWhile(_ == regimeBit).length
    val afterTerminator = math.min(bits.length, runLength + 1)
    val remaining = bits.drop(afterTerminator)
    val exponentBits = remaining.take(config.es)
    val exponent = exponentBits.foldLeft(0)((value, bit) => (value << 1) | bit) <<
      (config.es - exponentBits.length)
    val fractionBits = remaining.drop(config.es).take(config.maxFractionBits)
    val fractionRaw = fractionBits.foldLeft(BigInt(0))((value, bit) => (value << 1) | bit)
    val alignedFraction = fractionRaw << (config.maxFractionBits - fractionBits.length)
    val fraction = (BigInt(1) << config.maxFractionBits) | alignedFraction
    val regime = if (regimeBit == 1) runLength - 1 else -runLength
    ExpectedPosit(sign, regime * (1 << config.es) + exponent, fraction, false, false)
  }
}

object PositDecodeVerification extends App {
  private val widths = 4 to 8

  private def reset(dut: Module): Unit = {
    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def check(decoded: PositDecoded, expected: ExpectedPosit, context: String): Unit = {
    decoded.sign.expect(expected.sign.B, context)
    decoded.scale.expect(expected.scale, context)
    decoded.fraction.expect(expected.fraction, context)
    decoded.isZero.expect(expected.isZero.B, context)
    decoded.isNaR.expect(expected.isNaR.B, context)
  }

  private def verifyParallel(config: PositDecodeConfig): Unit = {
    simulate(new POSIT_DEC_PAR(config)) { dut =>
      reset(dut)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      for (code <- 0 until (1 << config.nbits)) {
        val context = s"parallel n=${config.nbits} code=0x${code.toHexString}"
        dut.io.in.bits.poke(code.U)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B, context)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B, context)
        check(dut.io.out.bits, PositReference.decodeStandard(code, config), context)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  private def chunks(word: Int, nbits: Int, bitsPerCycle: Int): Seq[Int] = {
    (0 until nbits by bitsPerCycle).map { consumed =>
      val validBits = math.min(bitsPerCycle, nbits - consumed)
      val shift = nbits - consumed - validBits
      val value = (word >> shift) & ((1 << validBits) - 1)
      value << (bitsPerCycle - validBits)
    }
  }

  private def verifyStream(config: PositDecodeConfig, bitsPerCycle: Int): Unit = {
    simulate(new POSIT_DEC_STREAM(config, bitsPerCycle)) { dut =>
      reset(dut)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      for (code <- 0 until (1 << config.nbits)) {
        val serialWord = PositReference.toSerialSignMagnitude(code, config)
        val context =
          s"stream n=${config.nbits} q=$bitsPerCycle code=0x${code.toHexString}"
        for (chunk <- chunks(serialWord, config.nbits, bitsPerCycle)) {
          dut.io.in.bits.poke(chunk.U)
          dut.io.in.valid.poke(true.B)
          dut.io.in.ready.expect(true.B, context)
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B, context)
        check(dut.io.out.bits, PositReference.decodeStandard(code, config), context)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }

  for (nbits <- widths) {
    val config = PositDecodeConfig(nbits = nbits, es = 1)
    verifyParallel(config)
    val groupChoices = Seq(1, 2, 4, nbits).distinct.filter(_ <= nbits)
    groupChoices.foreach(bitsPerCycle => verifyStream(config, bitsPerCycle))
  }
  println("Exhaustive Posit decode verification passed for n=4..8, es=1")
}

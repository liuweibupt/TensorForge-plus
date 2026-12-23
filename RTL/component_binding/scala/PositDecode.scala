package dotproduct

import chisel3._
import chisel3.util._
import DotProductUtils._

/*
 * Posit decode components for TensorForge+.
 *
 * The standard two's-complement magnitude and regime extraction follows the
 * BSD-3-Clause HardPosit PositExtractor structure (thoughtworks/
 * hardposit-chisel3, commit 86f143bbc388f80e012ebaa9e42e2a53d75fdb9f).
 * The chunked sign-magnitude stream parser is a new implementation of the
 * SerialPosit storage contract described by FlexPosit; no FlexPosit RTL was
 * available or copied. See THIRD_PARTY.md.
 */
case class PositDecodeConfig(nbits: Int = 8, es: Int = 1) {
  require(nbits >= es + 3, "Posit must contain sign, regime terminator, and exponent")
  require(es >= 0, "es must be non-negative")

  val maxFractionBits: Int = math.max(0, nbits - es - 3)
  val fractionWidth: Int = maxFractionBits + 1
  val countWidth: Int = math.max(1, log2Ceil(nbits + 1))
  val exponentWidth: Int = math.max(1, es)
  val fractionStorageWidth: Int = math.max(1, maxFractionBits)
  val scaleWidth: Int = log2Ceil(nbits) + es + 2
}

class PositDecoded(val config: PositDecodeConfig) extends Bundle {
  val sign = Bool()
  val scale = SInt(config.scaleWidth.W)
  val fraction = UInt(config.fractionWidth.W)
  val isZero = Bool()
  val isNaR = Bool()
}

object PositDecodeMath {
  def decodedFraction(raw: UInt, special: Bool, config: PositDecodeConfig): UInt = {
    val withHidden = if (config.maxFractionBits == 0) {
      1.U(1.W)
    } else {
      Cat(1.U(1.W), raw(config.maxFractionBits - 1, 0))
    }
    Mux(special, 0.U(config.fractionWidth.W), withHidden)
  }

  def scale(
      regimeBit: Bool,
      runLength: UInt,
      exponent: UInt,
      config: PositDecodeConfig,
  ): SInt = {
    val regime = Wire(SInt(config.scaleWidth.W))
    when(regimeBit) {
      regime := runLength.zext - 1.S
    }.otherwise {
      regime := -runLength.zext
    }
    ((regime << config.es) + exponent.zext).asSInt
  }
}

class PositParallelDecoderCore(val config: PositDecodeConfig) extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(config.nbits.W))
    val out = Output(new PositDecoded(config))
  })

  val sign = io.in(config.nbits - 1)
  val magnitude = Mux(sign, (~io.in + 1.U)(config.nbits - 1, 0), io.in)
  val payload = magnitude(config.nbits - 2, 0)
  val regimeBit = payload(config.nbits - 2)
  val mismatch = Mux(regimeBit, ~payload, payload)
  val runLength = Mux(
    mismatch.orR,
    PriorityEncoder(Reverse(mismatch)),
    (config.nbits - 1).U,
  ).pad(config.countWidth)
  val shiftAmount = runLength +& 2.U
  val expFraction = (magnitude << shiftAmount)(config.nbits - 1, 0)
  val exponent = if (config.es == 0) {
    0.U(config.exponentWidth.W)
  } else {
    expFraction(config.nbits - 1, config.nbits - config.es)
  }
  val fraction = if (config.maxFractionBits == 0) {
    0.U(config.fractionStorageWidth.W)
  } else {
    expFraction(
      config.nbits - config.es - 1,
      config.nbits - config.es - config.maxFractionBits,
    )
  }
  val isZero = !io.in.orR
  val isNaR = sign && !io.in(config.nbits - 2, 0).orR
  val special = isZero || isNaR

  io.out.sign := sign
  io.out.scale := Mux(
    special,
    0.S(config.scaleWidth.W),
    PositDecodeMath.scale(regimeBit, runLength, exponent, config),
  )
  io.out.fraction := PositDecodeMath.decodedFraction(fraction, special, config)
  io.out.isZero := isZero
  io.out.isNaR := isNaR
}

class POSIT_DEC_PAR(val config: PositDecodeConfig = PositDecodeConfig()) extends Module {
  override def desiredName = s"POSIT_DEC_PAR_n${config.nbits}_es${config.es}"

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(config.nbits.W)))
    val out = Decoupled(new PositDecoded(config))
  })

  val core = Module(new PositParallelDecoderCore(config))
  val decoded = Wire(Decoupled(new PositDecoded(config)))
  val decodedPipe = decoded.handshakePipeIf(true)

  core.io.in := io.in.bits
  io.in.ready := decoded.ready
  decoded.valid := io.in.valid
  decoded.bits := core.io.out
  io.out <> decodedPipe
}

class PositStreamState(val config: PositDecodeConfig) extends Bundle {
  val position = UInt(config.countWidth.W)
  val sign = Bool()
  val payloadNonZero = Bool()
  val regimeBit = Bool()
  val regimeDone = Bool()
  val runLength = UInt(config.countWidth.W)
  val exponent = UInt(config.exponentWidth.W)
  val exponentCount = UInt(config.countWidth.W)
  val fraction = UInt(config.fractionStorageWidth.W)
  val fractionCount = UInt(config.countWidth.W)
}

object PositStreamMath {
  def step(
      current: PositStreamState,
      bit: Bool,
      config: PositDecodeConfig,
  ): PositStreamState = {
    val next = Wire(new PositStreamState(config))
    next := current
    next.position := current.position + 1.U

    when(current.position === 0.U) {
      next.sign := bit
    }.elsewhen(current.position === 1.U) {
      next.payloadNonZero := bit
      next.regimeBit := bit
      next.runLength := 1.U
    }.otherwise {
      next.payloadNonZero := current.payloadNonZero || bit
      when(!current.regimeDone) {
        when(bit === current.regimeBit) {
          next.runLength := current.runLength + 1.U
        }.otherwise {
          next.regimeDone := true.B
        }
      }.elsewhen(current.exponentCount < config.es.U) {
        next.exponent := (current.exponent << 1) | bit
        next.exponentCount := current.exponentCount + 1.U
      }.elsewhen(current.fractionCount < config.maxFractionBits.U) {
        next.fraction := (current.fraction << 1) | bit
        next.fractionCount := current.fractionCount + 1.U
      }
    }
    next
  }

  def select(
      active: Bool,
      current: PositStreamState,
      stepped: PositStreamState,
  ): PositStreamState = {
    val selected = Wire(new PositStreamState(current.config))
    selected := Mux(active, stepped, current)
    selected
  }

  def decode(state: PositStreamState, config: PositDecodeConfig): PositDecoded = {
    val decoded = Wire(new PositDecoded(config))
    val isZero = !state.sign && !state.payloadNonZero
    val isNaR = state.sign && !state.payloadNonZero
    val special = isZero || isNaR
    val fraction = if (config.maxFractionBits == 0) {
      0.U(config.fractionStorageWidth.W)
    } else {
      val padding = config.maxFractionBits.U - state.fractionCount
      (state.fraction << padding)(config.maxFractionBits - 1, 0)
    }

    decoded.sign := state.sign
    decoded.scale := Mux(
      special,
      0.S(config.scaleWidth.W),
      PositDecodeMath.scale(state.regimeBit, state.runLength, state.exponent, config),
    )
    decoded.fraction := PositDecodeMath.decodedFraction(fraction, special, config)
    decoded.isZero := isZero
    decoded.isNaR := isNaR
    decoded
  }
}

class POSIT_DEC_STREAM(
    val config: PositDecodeConfig = PositDecodeConfig(),
    val bitsPerCycle: Int = 1,
) extends Module {
  require(bitsPerCycle >= 1 && bitsPerCycle <= config.nbits)
  override def desiredName =
    s"POSIT_DEC_STREAM_n${config.nbits}_es${config.es}_q${bitsPerCycle}"

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(bitsPerCycle.W)))
    val out = Decoupled(new PositDecoded(config))
  })

  val state = RegInit(0.U.asTypeOf(new PositStreamState(config)))
  val outputValid = RegInit(false.B)
  val outputBits = Reg(new PositDecoded(config))
  val completesWord = (state.position +& bitsPerCycle.U) >= config.nbits.U

  var nextState = state
  for (offset <- 0 until bitsPerCycle) {
    val active = (state.position +& offset.U) < config.nbits.U
    val bit = io.in.bits(bitsPerCycle - 1 - offset)
    val stepped = PositStreamMath.step(nextState, bit, config)
    nextState = PositStreamMath.select(active, nextState, stepped)
  }

  io.in.ready := !outputValid || io.out.ready
  io.out.valid := outputValid
  io.out.bits := outputBits

  when(io.out.fire) {
    outputValid := false.B
  }
  when(io.in.fire) {
    when(completesWord) {
      outputBits := PositStreamMath.decode(nextState, config)
      outputValid := true.B
      state := 0.U.asTypeOf(new PositStreamState(config))
    }.otherwise {
      state := nextState
    }
  }
}

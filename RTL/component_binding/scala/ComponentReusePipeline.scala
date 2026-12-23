package dotproduct

import chisel3._
import chisel3.util._

class ComponentProductFrontEnd(val config: ComponentReuseConfig) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(Vec(config.dimK, UInt(config.nbits.W)))
    val b = Input(Vec(config.dimK, UInt(config.nbits.W)))
    val accumulator = Input(new CanonicalNormalized)
    val outValid = Output(Bool())
    val out = Output(new ComponentProductPayload(config))
  })

  private val combinational = Wire(new ComponentProductPayload(config))
  for (index <- 0 until config.dimK) {
    val encoded = Wire(new EncodedPairInput(config.nbits))
    encoded.a := io.a(index)
    encoded.b := io.b(index)
    val posit = CanonicalProductCores.positPair(
      encoded,
      PositDecodeConfig(config.nbits, 1),
    )
    val floating = CanonicalProductCores.floatPair(encoded, config.floatConfig)
    val integer = CanonicalProductCores.intPair(encoded, config.nbits)
    val selectedA = MuxLookup(io.mode, CanonicalTermMath.invalid)(Seq(
      CanonicalFormatMode.Posit -> posit.a,
      CanonicalFormatMode.Float -> floating.a,
      CanonicalFormatMode.Integer -> integer.a,
    ))
    val selectedB = MuxLookup(io.mode, CanonicalTermMath.invalid)(Seq(
      CanonicalFormatMode.Posit -> posit.b,
      CanonicalFormatMode.Float -> floating.b,
      CanonicalFormatMode.Integer -> integer.b,
    ))
    combinational.products(index) := CanonicalProductMath.multiply(selectedA, selectedB)
  }
  combinational.mode := io.mode
  combinational.accumulator := io.accumulator
  combinational.modeError := io.mode > CanonicalFormatMode.Integer

  io.out := RegEnable(combinational, 0.U.asTypeOf(combinational), io.inValid)
  io.outValid := RegNext(io.inValid, false.B)
}

class AlignOperator(val config: ComponentReuseConfig) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new ComponentProductPayload(config))
    val outValid = Output(Bool())
    val out = Output(new AlignedPayload(config))
  })

  private var candidates: Seq[ScaleCandidate] = io.in.products.map { product =>
    val candidate = Wire(new ScaleCandidate)
    candidate.active := !product.isZero && !product.isSpecial
    candidate.scale := product.scale
    candidate
  }.toSeq
  private var delayed = io.in
  private var valid = io.inValid

  while (candidates.size > 1) {
    val enable = valid
    candidates = candidates.grouped(2).map { pair =>
      val maximum = ComponentReuseMath.maxCandidate(pair.head, pair(1))
      RegEnable(maximum, 0.U.asTypeOf(maximum), enable)
    }.toSeq
    delayed = RegEnable(delayed, 0.U.asTypeOf(delayed), enable)
    valid = RegNext(enable, false.B)
  }

  private val aligned = Wire(new AlignedPayload(config))
  private val maximum = candidates.head
  aligned.baseScale := Mux(maximum.active, maximum.scale, 0.S)
  aligned.isSpecial := delayed.products.map(_.isSpecial).reduce(_ || _)
  aligned.mode := delayed.mode
  aligned.accumulator := delayed.accumulator
  aligned.modeError := delayed.modeError
  for (index <- 0 until config.dimK) {
    val product = delayed.products(index)
    val shift = (aligned.baseScale - product.scale).asUInt
    val inactive = product.isZero || product.isSpecial
    val magnitude = Mux(
      inactive || shift >= CanonicalFormatConst.ProductWidth.U,
      0.U,
      product.significand >> shift,
    )
    aligned.values(index) := ComponentReuseMath.signedMagnitude(
      magnitude,
      product.sign,
      ComponentReuseConst.AlignWidth,
    )
  }

  io.out := RegEnable(aligned, 0.U.asTypeOf(aligned), valid)
  io.outValid := RegNext(valid, false.B)
}

class BoundAlign(val config: ComponentReuseConfig, val binding: ReuseBinding) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new ComponentProductPayload(config))
    val outValid = Output(Bool())
    val out = Output(new AlignedPayload(config))
  })

  private val operators = Seq.fill(binding.copies)(Module(new AlignOperator(config)))
  private val outputs = operators.zipWithIndex.map { case (operator, index) =>
    val active = binding.active(io.in.mode, index)
    operator.io.inValid := io.inValid && active
    operator.io.in := Mux(active, io.in, 0.U.asTypeOf(io.in))
    operator.io.outValid -> operator.io.out
  }
  io.outValid := outputs.map(_._1).reduce(_ || _)
  io.out := Mux1H(outputs)
}

class ReduceOperator(val config: ComponentReuseConfig) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new AlignedPayload(config))
    val outValid = Output(Bool())
    val out = Output(new ReducedPayload(config))
  })

  private var sums: Seq[SInt] = io.in.values.toSeq
  private var metadata = io.in
  private var valid = io.inValid
  while (sums.size > 1) {
    val enable = valid
    sums = sums.grouped(2).map { pair =>
      val sum = pair.head +& pair(1)
      RegEnable(sum, 0.S(sum.getWidth.W), enable)
    }.toSeq
    metadata = RegEnable(metadata, 0.U.asTypeOf(metadata), enable)
    valid = RegNext(enable, false.B)
  }

  io.out.sum := sums.head
  io.out.baseScale := metadata.baseScale
  io.out.isSpecial := metadata.isSpecial
  io.out.mode := metadata.mode
  io.out.accumulator := metadata.accumulator
  io.out.modeError := metadata.modeError
  io.outValid := valid
}

class BoundReduce(val config: ComponentReuseConfig, val binding: ReuseBinding) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new AlignedPayload(config))
    val outValid = Output(Bool())
    val out = Output(new ReducedPayload(config))
  })

  private val operators = Seq.fill(binding.copies)(Module(new ReduceOperator(config)))
  private val outputs = operators.zipWithIndex.map { case (operator, index) =>
    val active = binding.active(io.in.mode, index)
    operator.io.inValid := io.inValid && active
    operator.io.in := Mux(active, io.in, 0.U.asTypeOf(io.in))
    operator.io.outValid -> operator.io.out
  }
  io.outValid := outputs.map(_._1).reduce(_ || _)
  io.out := Mux1H(outputs)
}

class NormalizeOperator(val config: ComponentReuseConfig) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new ReducedPayload(config))
    val outValid = Output(Bool())
    val out = Output(new NormalizedPayload)
  })

  private val normalized = Wire(new NormalizedPayload)
  normalized.dot := ComponentReuseMath.normalize(
    io.in.sum,
    io.in.baseScale,
    io.in.isSpecial,
    ComponentReuseConst.ProductFractionBits,
  )
  normalized.mode := io.in.mode
  normalized.accumulator := io.in.accumulator
  normalized.modeError := io.in.modeError
  io.out := RegEnable(normalized, 0.U.asTypeOf(normalized), io.inValid)
  io.outValid := RegNext(io.inValid, false.B)
}

class BoundNormalize(val config: ComponentReuseConfig, val binding: ReuseBinding) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new ReducedPayload(config))
    val outValid = Output(Bool())
    val out = Output(new NormalizedPayload)
  })

  private val operators = Seq.fill(binding.copies)(Module(new NormalizeOperator(config)))
  private val outputs = operators.zipWithIndex.map { case (operator, index) =>
    val active = binding.active(io.in.mode, index)
    operator.io.inValid := io.inValid && active
    operator.io.in := Mux(active, io.in, 0.U.asTypeOf(io.in))
    operator.io.outValid -> operator.io.out
  }
  io.outValid := outputs.map(_._1).reduce(_ || _)
  io.out := Mux1H(outputs)
}

class AccumulateOperator extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new NormalizedPayload)
    val outValid = Output(Bool())
    val out = Output(new CanonicalNormalized)
    val modeError = Output(Bool())
  })

  private val intermediate = Wire(new AccumulatorIntermediate)
  private val dot = io.in.dot
  private val accumulator = io.in.accumulator
  private val dotActive = !dot.isZero && !dot.isSpecial
  private val accumulatorActive = !accumulator.isZero && !accumulator.isSpecial
  private val baseScale = Mux(
    !dotActive,
    accumulator.scale,
    Mux(!accumulatorActive, dot.scale, Mux(dot.scale >= accumulator.scale, dot.scale, accumulator.scale)),
  )
  intermediate.sum := ComponentReuseMath.alignNormalized(dot, baseScale) +&
    ComponentReuseMath.alignNormalized(accumulator, baseScale)
  intermediate.baseScale := Mux(dotActive || accumulatorActive, baseScale, 0.S)
  intermediate.isSpecial := dot.isSpecial || accumulator.isSpecial
  intermediate.modeError := io.in.modeError

  private val stageOne = RegEnable(intermediate, 0.U.asTypeOf(intermediate), io.inValid)
  private val stageOneValid = RegNext(io.inValid, false.B)
  private val accumulated = ComponentReuseMath.normalize(
    stageOne.sum,
    stageOne.baseScale,
    stageOne.isSpecial,
    ComponentReuseConst.NormalizedFractionBits,
  )
  io.out := RegEnable(accumulated, 0.U.asTypeOf(accumulated), stageOneValid)
  io.modeError := RegEnable(stageOne.modeError, false.B, stageOneValid)
  io.outValid := RegNext(stageOneValid, false.B)
}

class BoundAccumulate(val binding: ReuseBinding) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(new NormalizedPayload)
    val outValid = Output(Bool())
    val out = Output(new CanonicalNormalized)
    val modeError = Output(Bool())
  })

  private val operators = Seq.fill(binding.copies)(Module(new AccumulateOperator))
  private val outputs = operators.zipWithIndex.map { case (operator, index) =>
    val active = binding.active(io.in.mode, index)
    operator.io.inValid := io.inValid && active
    operator.io.in := Mux(active, io.in, 0.U.asTypeOf(io.in))
    operator.io.outValid -> operator
  }
  io.outValid := outputs.map(_._1).reduce(_ || _)
  io.out := Mux1H(outputs.map { case (valid, operator) => valid -> operator.io.out })
  io.modeError := Mux1H(outputs.map { case (valid, operator) => valid -> operator.io.modeError })
}

class ComponentReusePipeline(
    val config: ComponentReuseConfig,
    val policy: ComponentReusePolicy,
) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(Vec(config.dimK, UInt(config.nbits.W)))
    val b = Input(Vec(config.dimK, UInt(config.nbits.W)))
    val accumulator = Input(new CanonicalNormalized)
    val outValid = Output(Bool())
    val out = Output(new CanonicalNormalized)
    val modeError = Output(Bool())
  })

  private val products = Module(new ComponentProductFrontEnd(config))
  private val align = Module(new BoundAlign(config, policy.align))
  private val reduce = Module(new BoundReduce(config, policy.reduce))
  private val normalize = Module(new BoundNormalize(config, policy.normalize))
  private val accumulate = Module(new BoundAccumulate(policy.accumulate))

  products.io.inValid := io.inValid
  products.io.mode := io.mode
  products.io.a := io.a
  products.io.b := io.b
  products.io.accumulator := io.accumulator
  align.io.inValid := products.io.outValid
  align.io.in := products.io.out
  reduce.io.inValid := align.io.outValid
  reduce.io.in := align.io.out
  normalize.io.inValid := reduce.io.outValid
  normalize.io.in := reduce.io.out
  accumulate.io.inValid := normalize.io.outValid
  accumulate.io.in := normalize.io.out
  io.outValid := accumulate.io.outValid
  io.out := accumulate.io.out
  io.modeError := accumulate.io.modeError
}

class ComponentReuseTop(
    val config: ComponentReuseConfig,
    val policy: ComponentReusePolicy,
) extends Module {
  override def desiredName = s"COMP_PIPE_${config.tag}_${policy.tag}"
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(UInt((config.dimK * config.nbits).W))
    val b = Input(UInt((config.dimK * config.nbits).W))
    val accumulator = Input(UInt((new CanonicalNormalized).getWidth.W))
    val outValid = Output(Bool())
    val out = Output(UInt((new CanonicalNormalized).getWidth.W))
    val modeError = Output(Bool())
  })

  private val pipeline = Module(new ComponentReusePipeline(config, policy))
  pipeline.io.inValid := io.inValid
  pipeline.io.mode := io.mode
  pipeline.io.a := io.a.asTypeOf(pipeline.io.a)
  pipeline.io.b := io.b.asTypeOf(pipeline.io.b)
  pipeline.io.accumulator := io.accumulator.asTypeOf(pipeline.io.accumulator)
  io.outValid := pipeline.io.outValid
  io.out := pipeline.io.out.asUInt
  io.modeError := pipeline.io.modeError
}

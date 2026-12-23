package dotproduct

import chisel3._
import chisel3.simulator.EphemeralSimulator._

case class ExpectedNormalized(
    sign: Boolean,
    scale: Int,
    significand: BigInt,
    isZero: Boolean,
    isSpecial: Boolean,
)

object ComponentReuseReference {
  private val significandWidth = ComponentReuseConst.NormalizedSignificandWidth

  def decode(code: Int, mode: Int, config: ComponentReuseConfig): ExpectedCanonicalTerm = {
    mode match {
      case 0 => CanonicalFormatReference.posit(code, PositDecodeConfig(config.nbits, 1))
      case 1 => CanonicalFormatReference.floating(code, config.floatConfig)
      case 2 => CanonicalFormatReference.integer(code, config.nbits)
      case _ => ExpectedCanonicalTerm(false, 0, 0, isZero = false, isSpecial = false)
    }
  }

  def normalize(
      sum: BigInt,
      baseScale: Int,
      isSpecial: Boolean,
      fractionBits: Int,
  ): ExpectedNormalized = {
    val magnitude = sum.abs
    val isZero = magnitude == 0 && !isSpecial
    if (isSpecial) {
      return ExpectedNormalized(false, 0, 0, isZero = false, isSpecial = true)
    }
    if (isZero) {
      return ExpectedNormalized(false, 0, 0, isZero = true, isSpecial = false)
    }
    val msbIndex = magnitude.bitLength - 1
    val topBit = significandWidth - 1
    val significand = if (msbIndex > topBit) {
      magnitude >> (msbIndex - topBit)
    } else {
      magnitude << (topBit - msbIndex)
    }
    ExpectedNormalized(
      sign = sum < 0,
      scale = baseScale + msbIndex - fractionBits,
      significand = significand & ((BigInt(1) << significandWidth) - 1),
      isZero = false,
      isSpecial = false,
    )
  }

  private def alignedProduct(product: ExpectedCanonicalProduct, baseScale: Int): BigInt = {
    if (product.isZero || product.isSpecial) {
      return BigInt(0)
    }
    val shift = baseScale - product.scale
    val magnitude = if (shift >= CanonicalFormatConst.ProductWidth) {
      BigInt(0)
    } else {
      product.significand >> shift
    }
    if (product.sign) -magnitude else magnitude
  }

  private def alignNormalized(value: ExpectedNormalized, baseScale: Int): BigInt = {
    if (value.isZero || value.isSpecial) {
      return BigInt(0)
    }
    val shift = baseScale - value.scale
    val magnitude = if (shift >= significandWidth) BigInt(0) else value.significand >> shift
    if (value.sign) -magnitude else magnitude
  }

  def evaluate(
      a: Seq[Int],
      b: Seq[Int],
      mode: Int,
      config: ComponentReuseConfig,
      accumulator: ExpectedNormalized,
  ): ExpectedNormalized = {
    val products = a.zip(b).map { case (left, right) =>
      CanonicalFormatReference.product(
        decode(left, mode, config),
        decode(right, mode, config),
      )
    }
    val activeScales = products.filter(product => !product.isZero && !product.isSpecial).map(_.scale)
    val baseScale = if (activeScales.isEmpty) 0 else activeScales.max
    val dot = normalize(
      products.map(alignedProduct(_, baseScale)).sum,
      baseScale,
      products.exists(_.isSpecial),
      ComponentReuseConst.ProductFractionBits,
    )
    val dotActive = !dot.isZero && !dot.isSpecial
    val accumulatorActive = !accumulator.isZero && !accumulator.isSpecial
    val accumulationScale = if (!dotActive) {
      accumulator.scale
    } else if (!accumulatorActive) {
      dot.scale
    } else {
      dot.scale.max(accumulator.scale)
    }
    normalize(
      alignNormalized(dot, accumulationScale) + alignNormalized(accumulator, accumulationScale),
      if (dotActive || accumulatorActive) accumulationScale else 0,
      dot.isSpecial || accumulator.isSpecial,
      ComponentReuseConst.NormalizedFractionBits,
    )
  }
}

class ComponentReuseVerificationHarness(val config: ComponentReuseConfig) extends Module {
  private val policies = ComponentReusePolicies.stageAndCumulative
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(UInt((config.dimK * config.nbits).W))
    val b = Input(UInt((config.dimK * config.nbits).W))
    val accumulator = Input(new CanonicalNormalized)
    val outValid = Output(Vec(policies.size, Bool()))
    val out = Output(Vec(policies.size, new CanonicalNormalized))
    val modeError = Output(Vec(policies.size, Bool()))
  })

  for ((policy, index) <- policies.zipWithIndex) {
    val component = Module(new ComponentReuseTop(config, policy))
    component.io.inValid := io.inValid
    component.io.mode := io.mode
    component.io.a := io.a
    component.io.b := io.b
    component.io.accumulator := io.accumulator.asUInt
    io.outValid(index) := component.io.outValid
    io.out(index) := component.io.out.asTypeOf(new CanonicalNormalized)
    io.modeError(index) := component.io.modeError
  }
}

object ComponentReuseVerification extends App {
  private case class Stimulus(
      label: String,
      mode: Int,
      a: Seq[Int],
      b: Seq[Int],
      accumulator: ExpectedNormalized,
  )

  private val policies = ComponentReusePolicies.stageAndCumulative
  private val dimensions = Seq(4, 16, 32, 64)
  private val zeroAccumulator = ExpectedNormalized(false, 0, 0, isZero = true, isSpecial = false)
  private val nonzeroAccumulator = ExpectedNormalized(
    false,
    1,
    BigInt(1) << (ComponentReuseConst.NormalizedSignificandWidth - 1),
    isZero = false,
    isSpecial = false,
  )

  private def basicStimulus(
      k: Int,
      mode: Int,
      seed: Int,
      accumulator: ExpectedNormalized,
  ): Stimulus = {
    val values = mode match {
      case 0 => Seq(0x40, 0x48, 0x38, 0x30, 0x50, 0x28)
      case 1 => Seq(0x38, 0x40, 0x30, 0xB8, 0x28, 0x42)
      case 2 => Seq(1, 2, 3, 0xFE, 0xFD, 4)
    }
    val left = Seq.tabulate(k)(index => values((index + seed) % values.size))
    val right = Seq.tabulate(k)(index => values((2 * index + seed + 1) % values.size))
    Stimulus(s"ordinary-$seed", mode, left, right, accumulator)
  }

  private def traffic(k: Int): Seq[Option[Stimulus]] = {
    val ordinary = for {
      seed <- 0 until 6
      accumulator <- Seq(zeroAccumulator, nonzeroAccumulator)
      mode <- 0 to 2
    } yield Some(basicStimulus(k, mode, seed, accumulator))

    def pattern(codes: Int*): Seq[Int] = Seq.tabulate(k)(index => codes(index % codes.size))

    val negativeAccumulator = nonzeroAccumulator.copy(sign = true)
    val specialAccumulator = zeroAccumulator.copy(isZero = false, isSpecial = true)
    // FP8 products with scale differences 15 and 16 straddle the alignment cutoff.
    val cutoffA = Seq(0x70, 0x37, 0x2f).padTo(k, 0)
    val cutoffB = Seq(0x70, 0x3f, 0x3f).padTo(k, 0)
    val directed = Seq(
      Stimulus("posit-exponent-span", 0, pattern(0x7f, 0x01), pattern(0x7f, 0x01), zeroAccumulator),
      Stimulus("fp-alignment-cutoff", 1, cutoffA, cutoffB, zeroAccumulator),
      Stimulus("int-extrema", 2, pattern(0x80, 0x7f), pattern(0x80), negativeAccumulator),
      Stimulus("posit-nar", 0, pattern(0x80, 0x40), pattern(0x40), nonzeroAccumulator),
      Stimulus("invalid-mode", 3, pattern(0), pattern(0), zeroAccumulator),
      Stimulus("fp-special", 1, pattern(0x78, 0xff, 0x01), pattern(0, 0x38, 0x01), zeroAccumulator),
      Stimulus("int-cancellation", 2, pattern(0x7f, 0x81), pattern(0x80), zeroAccumulator),
      Stimulus("posit-cancellation-with-C", 0, pattern(0x7f, 0x81), pattern(0x7f), negativeAccumulator),
      Stimulus("fp-subnormals", 1, pattern(0x01, 0x07), pattern(0x01), zeroAccumulator),
      Stimulus("int-zero-with-special-C", 2, pattern(0), pattern(0x80), specialAccumulator),
      Stimulus("posit-zero-with-C", 0, pattern(0), pattern(0x7f), nonzeroAccumulator),
      Stimulus("fp-cancellation", 1, pattern(0x77, 0xf7), pattern(0x77), zeroAccumulator),
    ).map(Some(_))

    val random = new scala.util.Random(0x5446L + k)
    def finiteCode(mode: Int): Int = mode match {
      case 0 =>
        val code = random.nextInt(255)
        if (code < 0x80) code else code + 1
      case 1 => random.nextInt(0x78) | (random.nextInt(2) << 7)
      case 2 => random.nextInt(256)
    }
    val sampled = for {
      seed <- 0 until 32
      mode <- 0 to 2
    } yield Some(Stimulus(
      s"sample-$seed",
      mode,
      Seq.fill(k)(finiteCode(mode)),
      Seq.fill(k)(finiteCode(mode)),
      nonzeroAccumulator.copy(
        sign = random.nextBoolean(),
        scale = random.nextInt(41) - 20,
        significand = BigInt(0x8000 + random.nextInt(0x8000)),
      ),
    ))

    ordinary ++ Seq(None) ++ directed ++ Seq(None) ++ sampled
  }

  private def drive(dut: ComponentReuseVerificationHarness, stimulus: Stimulus): Unit = {
    def pack(lanes: Seq[Int]): BigInt = lanes.reverse.foldLeft(BigInt(0)) { (word, lane) =>
      (word << dut.config.nbits) | lane
    }
    dut.io.mode.poke(stimulus.mode.U)
    dut.io.a.poke(pack(stimulus.a).U)
    dut.io.b.poke(pack(stimulus.b).U)
    dut.io.accumulator.sign.poke(stimulus.accumulator.sign.B)
    dut.io.accumulator.scale.poke(stimulus.accumulator.scale.S)
    dut.io.accumulator.significand.poke(stimulus.accumulator.significand.U)
    dut.io.accumulator.isZero.poke(stimulus.accumulator.isZero.B)
    dut.io.accumulator.isSpecial.poke(stimulus.accumulator.isSpecial.B)
  }

  private def checkOutput(actual: CanonicalNormalized, expected: ExpectedNormalized, context: String): Unit = {
    actual.sign.expect(expected.sign.B, context)
    actual.scale.expect(expected.scale.S, context)
    actual.significand.expect(expected.significand.U, context)
    actual.isZero.expect(expected.isZero.B, context)
    actual.isSpecial.expect(expected.isSpecial.B, context)
  }

  private def verify(k: Int): Unit = {
    val config = ComponentReuseConfig(k, FloatFormatConfig(nbits = 8, exponentBits = 4))
    val latency = 2 * config.reductionLevels + 5
    val schedule = traffic(k)
    val expected = schedule.map(_.map { stimulus =>
      val numerical = Option.when(stimulus.mode != 3)(ComponentReuseReference.evaluate(
        stimulus.a, stimulus.b, stimulus.mode, config, stimulus.accumulator,
      ))
      stimulus.label -> numerical
    })
    simulate(new ComponentReuseVerificationHarness(config)) { dut =>
      dut.reset.poke(true.B)
      dut.io.inValid.poke(false.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      for ((input, cycle) <- (schedule ++ Seq.fill(latency)(None)).zipWithIndex) {
        dut.io.inValid.poke(input.nonEmpty.B)
        input.foreach(drive(dut, _))
        dut.clock.step()

        val retired = expected.lift(cycle + 1 - latency).flatten
        val label = retired.map(_._1).getOrElse("bubble")
        for ((policy, index) <- policies.zipWithIndex) {
          val context = s"K=$k policy=${policy.tag} output-cycle=${cycle + 1} stimulus=$label"
          dut.io.outValid(index).expect(retired.nonEmpty.B, context)
          retired.foreach { case (_, result) =>
            dut.io.modeError(index).expect(result.isEmpty.B, context)
            result.foreach(checkOutput(dut.io.out(index), _, context))
          }
        }
      }
    }
    val valid = expected.count(_.exists(_._2.nonEmpty))
    val invalid = expected.count(_.exists(_._2.isEmpty))
    println(s"PASS K=$k latency=$latency policies=${policies.size} " +
      s"reference_outputs=${valid * policies.size} invalid_mode_outputs=${invalid * policies.size}")
  }

  // Export cycle-by-cycle oracle vectors for the standalone SystemVerilog test.
  private def exportVectors(k: Int): Unit = {
    val config = ComponentReuseConfig(k, FloatFormatConfig(8, 4))
    val latency = 2 * config.reductionLevels + 5
    def bits(v: Boolean) = if (v) 1 else 0
    def packed(v: ExpectedNormalized): BigInt =
      (BigInt(bits(v.sign)) << 28) | (BigInt(v.scale & 1023) << 18) |
        (v.significand << 2) | (bits(v.isZero) << 1) | bits(v.isSpecial)
    def word(xs: Seq[Int]) = xs.reverse.foldLeft(BigInt(0))((w, x) => (w << 8) | x)
    val idle = Stimulus("idle", 0, Nil, Nil, zeroAccumulator)
    val schedule = traffic(k)
    val vectors = (schedule ++ Seq.fill(latency)(None)).zipWithIndex.map { case (input, cycle) =>
      val s = input.getOrElse(idle)
      val output = schedule.lift(cycle + 1 - latency).flatten
      val result = output.filter(_.mode != 3).map { x =>
        packed(ComponentReuseReference.evaluate(x.a, x.b, x.mode, config, x.accumulator))
      }.getOrElse(BigInt(0))
      Seq[BigInt](bits(input.nonEmpty), s.mode, word(s.a), word(s.b), packed(s.accumulator),
        bits(output.nonEmpty), bits(output.exists(_.mode == 3)), result).map(_.toString(16)).mkString(" ")
    }
    val dir = java.nio.file.Files.createDirectories(java.nio.file.Paths.get("generated"))
    java.nio.file.Files.writeString(dir.resolve(s"K$k.txt"), vectors.mkString("", "\n", "\n"))
  }

  private val exportOnly = args.headOption.contains("--vectors")
  private val widths = if (exportOnly) args.drop(1) else args
  private val selected = if (widths.isEmpty) dimensions else widths.toSeq.map(_.toInt)
  require(selected.distinct == selected && selected.forall(dimensions.contains),
    s"select distinct K values from ${dimensions.mkString(", ")}")
  if (exportOnly) selected.foreach(exportVectors) else selected.foreach(verify)
}

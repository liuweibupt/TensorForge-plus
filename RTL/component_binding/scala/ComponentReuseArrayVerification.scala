package dotproduct

import chisel3._
import chisel3.simulator.EphemeralSimulator._

class ComponentReuseArrayVerificationHarness(val config: ComponentArrayConfig) extends Module {
  private val topologies = MovementTopology.values
  private val policies = ComponentReusePolicies.arrayRepresentatives
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(Vec(config.dimM, Vec(config.unit.dimK, UInt(config.unit.nbits.W))))
    val b = Input(Vec(config.dimN, Vec(config.unit.dimK, UInt(config.unit.nbits.W))))
    val accumulators = Input(Vec(config.dimM, Vec(config.dimN, new CanonicalNormalized)))
    val outValid = Output(Vec(topologies.size, Vec(policies.size, Bool())))
    val out = Output(Vec(
      topologies.size,
      Vec(policies.size, Vec(config.dimM, Vec(config.dimN, new CanonicalNormalized))),
    ))
    val modeError = Output(Vec(topologies.size, Vec(policies.size, Bool())))
  })

  for ((topology, topologyIndex) <- topologies.zipWithIndex) {
    for ((policy, policyIndex) <- policies.zipWithIndex) {
      val array = Module(new ComponentReuseArray(config, policy, topology))
      array.io.inValid := io.inValid
      array.io.mode := io.mode
      array.io.a := io.a
      array.io.b := io.b
      array.io.accumulators := io.accumulators
      io.outValid(topologyIndex)(policyIndex) := array.io.outValid
      io.out(topologyIndex)(policyIndex) := array.io.out
      io.modeError(topologyIndex)(policyIndex) := array.io.modeError
    }
  }
}

object ComponentReuseArrayVerification extends App {
  private case class VerificationPoint(topologyIndex: Int, policyIndex: Int, mode: Int)

  private val unitConfig = ComponentReuseConfig(
    dimK = 4,
    floatConfig = FloatFormatConfig(nbits = 8, exponentBits = 4),
  )
  private val arrayConfig = ComponentArrayConfig(dimM = 2, dimN = 2, unit = unitConfig)
  private val topologies = MovementTopology.values
  private val policies = ComponentReusePolicies.arrayRepresentatives
  private val zeroAccumulator = ExpectedNormalized(false, 0, 0, isZero = true, isSpecial = false)

  private def values(mode: Int): Seq[Int] = mode match {
    case 0 => Seq(0x40, 0x48, 0x38, 0x30, 0x50, 0x28, 0x44, 0x34)
    case 1 => Seq(0x38, 0x40, 0x30, 0xB8, 0x28, 0x42, 0x34, 0xBC)
    case 2 => Seq(1, 2, 3, 0xFE, 0xFD, 4, 5, 0xFA)
  }

  private def pokeAccumulator(value: CanonicalNormalized): Unit = {
    value.sign.poke(false.B)
    value.scale.poke(0.S)
    value.significand.poke(0.U)
    value.isZero.poke(true.B)
    value.isSpecial.poke(false.B)
  }

  private def checkValue(
      actual: CanonicalNormalized,
      expected: ExpectedNormalized,
      context: String,
  ): Unit = {
    actual.sign.expect(expected.sign.B, context)
    actual.scale.expect(expected.scale.S, context)
    actual.significand.expect(expected.significand.U, context)
    actual.isZero.expect(expected.isZero.B, context)
    actual.isSpecial.expect(expected.isSpecial.B, context)
  }

  private def driveOperands(
      dut: ComponentReuseArrayVerificationHarness,
      mode: Int,
  ): (Seq[Seq[Int]], Seq[Seq[Int]]) = {
    val source = values(mode)
    val rows = Seq.tabulate(arrayConfig.dimM, unitConfig.dimK) { (row, index) =>
      source((row * 2 + index) % source.size)
    }
    val columns = Seq.tabulate(arrayConfig.dimN, unitConfig.dimK) { (column, index) =>
      source((column * 3 + index + 1) % source.size)
    }
    for (row <- 0 until arrayConfig.dimM; index <- 0 until unitConfig.dimK) {
      dut.io.a(row)(index).poke(rows(row)(index).U)
    }
    for (column <- 0 until arrayConfig.dimN; index <- 0 until unitConfig.dimK) {
      dut.io.b(column)(index).poke(columns(column)(index).U)
    }
    rows -> columns
  }

  private def checkOutput(
      dut: ComponentReuseArrayVerificationHarness,
      expected: Seq[Seq[ExpectedNormalized]],
      point: VerificationPoint,
  ): Unit = {
    dut.io.outValid(point.topologyIndex)(point.policyIndex).expect(true.B)
    dut.io.modeError(point.topologyIndex)(point.policyIndex).expect(false.B)
    for (row <- 0 until arrayConfig.dimM; column <- 0 until arrayConfig.dimN) {
      checkValue(
        dut.io.out(point.topologyIndex)(point.policyIndex)(row)(column),
        expected(row)(column),
        s"topology=${point.topologyIndex} policy=${point.policyIndex} " +
          s"mode=${point.mode} row=$row column=$column",
      )
    }
  }

  private def verifyMode(dut: ComponentReuseArrayVerificationHarness, mode: Int): Unit = {
    dut.io.mode.poke(mode.U)
    val (rows, columns) = driveOperands(dut, mode)
    val expected = Seq.tabulate(arrayConfig.dimM, arrayConfig.dimN) { (row, column) =>
      ComponentReuseReference.evaluate(
        rows(row),
        columns(column),
        mode,
        unitConfig,
        zeroAccumulator,
      )
    }
    dut.io.inValid.poke(true.B)
    dut.clock.step()
    dut.io.inValid.poke(false.B)
    val latencies = topologies.map { topology =>
      2 * unitConfig.reductionLevels + 5 + topology.skew(arrayConfig.dimM - 1, arrayConfig.dimN - 1)
    }
    for (elapsed <- 1 to latencies.max) {
      for ((latency, topologyIndex) <- latencies.zipWithIndex; policyIndex <- policies.indices) {
        val outputValid = elapsed == latency
        dut.io.outValid(topologyIndex)(policyIndex).expect(outputValid.B)
        if (outputValid) {
          checkOutput(dut, expected, VerificationPoint(topologyIndex, policyIndex, mode))
        }
      }
      dut.clock.step()
    }
  }

  simulate(new ComponentReuseArrayVerificationHarness(arrayConfig)) { dut =>
    dut.reset.poke(true.B)
    dut.io.inValid.poke(false.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
    for (row <- 0 until arrayConfig.dimM; column <- 0 until arrayConfig.dimN) {
      pokeAccumulator(dut.io.accumulators(row)(column))
    }
    (0 to 2).foreach(verifyMode(dut, _))
  }
  println("Component-reuse array verification passed for 27 topology/policy/mode cases")
}

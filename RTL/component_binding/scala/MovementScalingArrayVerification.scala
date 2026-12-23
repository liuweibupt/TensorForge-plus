package dotproduct

import chisel3._
import chisel3.simulator.EphemeralSimulator._

class MovementScalingVerificationHarness(
    val config: ComponentArrayConfig,
    val topologies: Seq[MovementTopology],
) extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(Vec(config.dimM, Vec(config.unit.dimK, UInt(config.unit.nbits.W))))
    val b = Input(Vec(config.dimN, Vec(config.unit.dimK, UInt(config.unit.nbits.W))))
    val outValid = Output(Vec(
      topologies.size,
      Vec(config.dimM, Vec(config.dimN, Bool())),
    ))
    val out = Output(Vec(
      topologies.size,
      Vec(config.dimM, Vec(config.dimN, new CanonicalNormalized)),
    ))
    val modeError = Output(Vec(topologies.size, Bool()))
  })

  for ((topology, index) <- topologies.zipWithIndex) {
    val array = Module(new MovementScalingArray(config, topology))
    array.io.inValid := io.inValid
    array.io.mode := io.mode
    array.io.a := io.a
    array.io.b := io.b
    io.outValid(index) := array.io.outValid
    io.out(index) := array.io.out
    io.modeError(index) := array.io.modeError
  }
}

object MovementScalingArrayVerification extends App {
  private case class Operands(rows: Seq[Seq[Int]], columns: Seq[Seq[Int]])

  private val unit = ComponentReuseConfig(
    dimK = 4,
    floatConfig = FloatFormatConfig(nbits = 8, exponentBits = 4),
  )
  private val config = ComponentArrayConfig(dimM = 2, dimN = 3, unit = unit)
  private val topologies: Seq[MovementTopology] = MovementScalingTopologies.values
  private val zero = ExpectedNormalized(false, 0, 0, isZero = true, isSpecial = false)
  private val transactionsPerMode = 3

  private def source(mode: Int): Seq[Int] = mode match {
    case 0 => Seq(0x40, 0x48, 0x38, 0x30, 0x50, 0x28, 0x44, 0x34)
    case 1 => Seq(0x38, 0x40, 0x30, 0xB8, 0x28, 0x42, 0x34, 0xBC)
    case 2 => Seq(1, 2, 3, 0xFE, 0xFD, 4, 5, 0xFA)
  }

  private def initialize(dut: MovementScalingVerificationHarness): Unit = {
    dut.io.inValid.poke(false.B)
  }

  private def buildOperands(mode: Int, transaction: Int): Operands = {
    val values = source(mode)
    val rows = Seq.tabulate(config.dimM, unit.dimK) { (row, index) =>
      values((2 * row + index + transaction) % values.size)
    }
    val columns = Seq.tabulate(config.dimN, unit.dimK) { (column, index) =>
      values((3 * column + index + 2 * transaction + 1) % values.size)
    }
    Operands(rows, columns)
  }

  private def driveOperands(dut: MovementScalingVerificationHarness, operands: Operands): Unit = {
    for (row <- operands.rows.indices; index <- operands.rows(row).indices) {
      dut.io.a(row)(index).poke(operands.rows(row)(index).U)
    }
    for (column <- operands.columns.indices; index <- operands.columns(column).indices) {
      dut.io.b(column)(index).poke(operands.columns(column)(index).U)
    }
  }

  private def expected(operands: Operands, mode: Int) =
    Seq.tabulate(config.dimM, config.dimN) { (row, column) =>
      ComponentReuseReference.evaluate(
        operands.rows(row),
        operands.columns(column),
        mode,
        unit,
        zero,
      )
    }

  private def checkValue(
      actual: CanonicalNormalized,
      value: ExpectedNormalized,
      label: String,
  ): Unit = {
    actual.sign.expect(value.sign.B, label)
    actual.scale.expect(value.scale.S, label)
    actual.significand.expect(value.significand.U, label)
    actual.isZero.expect(value.isZero.B, label)
    actual.isSpecial.expect(value.isSpecial.B, label)
  }

  private def verifyMode(dut: MovementScalingVerificationHarness, mode: Int): Unit = {
    dut.io.mode.poke(mode.U)
    val inputs = Seq.tabulate(transactionsPerMode)(buildOperands(mode, _))
    val references = inputs.map(expected(_, mode))
    val baseLatency = 2 * unit.reductionLevels + 5
    val maxLatency = baseLatency + topologies.map(_.skew(config.dimM - 1, config.dimN - 1)).max
    val cycles = maxLatency + transactionsPerMode - 1
    for (cycle <- 0 until cycles) {
      val hasInput = cycle < transactionsPerMode
      if (hasInput) driveOperands(dut, inputs(cycle))
      dut.io.inValid.poke(hasInput.B)
      dut.clock.step()
      val elapsed = cycle + 1
      for ((topology, topologyIndex) <- topologies.zipWithIndex) {
        dut.io.modeError(topologyIndex).expect(false.B)
        for (row <- 0 until config.dimM; column <- 0 until config.dimN) {
          val latency = baseLatency + topology.skew(row, column)
          val transaction = elapsed - latency
          val outputValid = transaction >= 0 && transaction < transactionsPerMode
          dut.io.outValid(topologyIndex)(row)(column).expect(outputValid.B)
          if (outputValid) {
            val label = s"topology=$topologyIndex mode=$mode transaction=$transaction " +
              s"row=$row column=$column"
            checkValue(
              dut.io.out(topologyIndex)(row)(column),
              references(transaction)(row)(column),
              label,
            )
          }
        }
      }
    }
    dut.io.inValid.poke(false.B)
  }

  assert(MovementScalingTopologies.grouped.skew(15, 15) == 6)
  assert(GroupedTopology(2, 2).skew(4, 6) == 5)
  assert(GroupedTopology(8, 8).skew(16, 24) == 5)
  assert(GroupedTopology(16, 16).skew(16, 32) == 3)
  assert(MovementScalingTopologies.values.map(_.tag).distinct.size == 7)
  simulate(new MovementScalingVerificationHarness(config, topologies)) { dut =>
    dut.reset.poke(true.B)
    initialize(dut)
    dut.clock.step(2)
    dut.reset.poke(false.B)
    (0 to 2).foreach(verifyMode(dut, _))
  }
  println("Movement-scaling verification passed for 21 topology/mode cases " +
    s"with $transactionsPerMode back-to-back tiles per mode")
}

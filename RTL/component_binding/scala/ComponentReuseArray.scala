package dotproduct

import chisel3._
import chisel3.util._

sealed abstract class MovementTopology(val tag: String) {
  def skew(row: Int, column: Int): Int
}

case object BroadcastTopology extends MovementTopology("BROADCAST") {
  override def skew(row: Int, column: Int): Int = 0
}

case object MixedTopology extends MovementTopology("MIXED") {
  override def skew(row: Int, column: Int): Int = row
}

case object SystolicTopology extends MovementTopology("SYSTOLIC") {
  override def skew(row: Int, column: Int): Int = row + column
}

case class GroupedTopology(groupRows: Int, groupColumns: Int)
    extends MovementTopology(s"GROUPED_R${groupRows}_C${groupColumns}") {
  require(groupRows > 0, "groupRows must be positive")
  require(groupColumns > 0, "groupColumns must be positive")

  override def skew(row: Int, column: Int): Int =
    row / groupRows + column / groupColumns
}

object MovementTopology {
  val values: Seq[MovementTopology] = Seq(
    BroadcastTopology,
    MixedTopology,
    SystolicTopology,
  )
}

object MovementScalingTopologies {
  val LocalBroadcastEdges: Seq[Int] = Seq(2, 4, 8, 16)
  val groupedSweep: Seq[GroupedTopology] = LocalBroadcastEdges.map { edge =>
    GroupedTopology(groupRows = edge, groupColumns = edge)
  }
  val grouped: GroupedTopology = groupedSweep.find(_.groupRows == 4).get
  val values: Seq[MovementTopology] =
    Seq(BroadcastTopology, MixedTopology) ++ groupedSweep ++ Seq(SystolicTopology)
}

case class ComponentArrayConfig(
    dimM: Int,
    dimN: Int,
    unit: ComponentReuseConfig,
) {
  require(dimM > 0, "dimM must be positive")
  require(dimN > 0, "dimN must be positive")

  val tag: String = s"M${dimM}_N${dimN}_${unit.tag}"
}

class ComponentPeControl extends Bundle {
  val mode = UInt(2.W)
  val accumulator = new CanonicalNormalized
}

class ComponentPeResult extends Bundle {
  val value = new CanonicalNormalized
  val modeError = Bool()
}

class ComponentReuseArray(
    val config: ComponentArrayConfig,
    val policy: ComponentReusePolicy,
    val topology: MovementTopology,
) extends Module {
  private val dimM = config.dimM
  private val dimN = config.dimN
  private val unit = config.unit

  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(Vec(dimM, Vec(unit.dimK, UInt(unit.nbits.W))))
    val b = Input(Vec(dimN, Vec(unit.dimK, UInt(unit.nbits.W))))
    val accumulators = Input(Vec(dimM, Vec(dimN, new CanonicalNormalized)))
    val outValid = Output(Bool())
    val out = Output(Vec(dimM, Vec(dimN, new CanonicalNormalized)))
    val modeError = Output(Bool())
  })

  private def delay[T <: Data](input: T, inputValid: Bool, cycles: Int): (T, Bool) = {
    var data: T = input
    var valid = inputValid
    for (_ <- 0 until cycles) {
      val enable = valid
      data = RegEnable(data, 0.U.asTypeOf(data), enable)
      valid = RegNext(enable, false.B)
    }
    data -> valid
  }

  private val deliveredA = Wire(Vec(dimM, Vec(dimN, Vec(unit.dimK, UInt(unit.nbits.W)))))
  private val deliveredB = Wire(Vec(dimM, Vec(dimN, Vec(unit.dimK, UInt(unit.nbits.W)))))
  private val deliveredAValid = Wire(Vec(dimM, Vec(dimN, Bool())))
  private val deliveredBValid = Wire(Vec(dimM, Vec(dimN, Bool())))

  private def connectBroadcast(): Unit = {
    for (row <- 0 until dimM; column <- 0 until dimN) {
      deliveredA(row)(column) := io.a(row)
      deliveredB(row)(column) := io.b(column)
      deliveredAValid(row)(column) := io.inValid
      deliveredBValid(row)(column) := io.inValid
    }
  }

  private def connectMixed(): Unit = {
    for (row <- 0 until dimM) {
      val (rowA, rowValid) = delay(io.a(row), io.inValid, row)
      for (column <- 0 until dimN) {
        deliveredA(row)(column) := rowA
        deliveredAValid(row)(column) := rowValid
      }
    }
    for (column <- 0 until dimN) {
      var data = io.b(column)
      var valid = io.inValid
      for (row <- 0 until dimM) {
        deliveredB(row)(column) := data
        deliveredBValid(row)(column) := valid
        val delayed = delay(data, valid, 1)
        data = delayed._1
        valid = delayed._2
      }
    }
  }

  private def connectSystolic(): Unit = {
    for (row <- 0 until dimM) {
      val boundary = delay(io.a(row), io.inValid, row)
      var data = boundary._1
      var valid = boundary._2
      for (column <- 0 until dimN) {
        deliveredA(row)(column) := data
        deliveredAValid(row)(column) := valid
        val delayed = delay(data, valid, 1)
        data = delayed._1
        valid = delayed._2
      }
    }
    for (column <- 0 until dimN) {
      val boundary = delay(io.b(column), io.inValid, column)
      var data = boundary._1
      var valid = boundary._2
      for (row <- 0 until dimM) {
        deliveredB(row)(column) := data
        deliveredBValid(row)(column) := valid
        val delayed = delay(data, valid, 1)
        data = delayed._1
        valid = delayed._2
      }
    }
  }

  private def connectGrouped(grouped: GroupedTopology): Unit = {
    val columnGroups = (dimN + grouped.groupColumns - 1) / grouped.groupColumns
    val rowGroups = (dimM + grouped.groupRows - 1) / grouped.groupRows
    for (row <- 0 until dimM) {
      var delivery = delay(io.a(row), io.inValid, row / grouped.groupRows)
      for (group <- 0 until columnGroups) {
        val firstColumn = group * grouped.groupColumns
        val lastColumn = (firstColumn + grouped.groupColumns).min(dimN)
        for (column <- firstColumn until lastColumn) {
          deliveredA(row)(column) := delivery._1
          deliveredAValid(row)(column) := delivery._2
        }
        if (group + 1 < columnGroups) delivery = delay(delivery._1, delivery._2, 1)
      }
    }
    for (column <- 0 until dimN) {
      var delivery = delay(io.b(column), io.inValid, column / grouped.groupColumns)
      for (group <- 0 until rowGroups) {
        val firstRow = group * grouped.groupRows
        val lastRow = (firstRow + grouped.groupRows).min(dimM)
        for (row <- firstRow until lastRow) {
          deliveredB(row)(column) := delivery._1
          deliveredBValid(row)(column) := delivery._2
        }
        if (group + 1 < rowGroups) delivery = delay(delivery._1, delivery._2, 1)
      }
    }
  }

  topology match {
    case BroadcastTopology => connectBroadcast()
    case MixedTopology => connectMixed()
    case grouped: GroupedTopology => connectGrouped(grouped)
    case SystolicTopology => connectSystolic()
  }

  private val maxSkew = topology.skew(dimM - 1, dimN - 1)
  private val alignedValid = Wire(Vec(dimM, Vec(dimN, Bool())))
  private val alignedError = Wire(Vec(dimM, Vec(dimN, Bool())))
  private val processingElements = Seq.tabulate(dimM, dimN) { case (row, column) =>
    val pe = Module(new ComponentReusePipeline(unit, policy))
    val control = Wire(new ComponentPeControl)
    control.mode := io.mode
    control.accumulator := io.accumulators(row)(column)
    val controlDelivery = delay(control, io.inValid, topology.skew(row, column))
    val localValid = deliveredAValid(row)(column) && deliveredBValid(row)(column) &&
      controlDelivery._2

    pe.io.inValid := localValid
    pe.io.mode := controlDelivery._1.mode
    pe.io.a := deliveredA(row)(column)
    pe.io.b := deliveredB(row)(column)
    pe.io.accumulator := controlDelivery._1.accumulator

    val result = Wire(new ComponentPeResult)
    result.value := pe.io.out
    result.modeError := pe.io.modeError
    val aligned = delay(
      result,
      pe.io.outValid,
      maxSkew - topology.skew(row, column),
    )
    io.out(row)(column) := aligned._1.value
    alignedValid(row)(column) := aligned._2
    alignedError(row)(column) := aligned._1.modeError && aligned._2
    pe
  }

  io.outValid := alignedValid.asUInt.andR
  io.modeError := alignedError.asUInt.orR
}

class ComponentReuseArrayTop(
    val config: ComponentArrayConfig,
    val policy: ComponentReusePolicy,
    val topology: MovementTopology,
) extends Module {
  override def desiredName = s"COMP_ARRAY_${topology.tag}_${config.tag}_${policy.tag}"
  private val normalizedWidth = (new CanonicalNormalized).getWidth
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(UInt((config.dimM * config.unit.dimK * config.unit.nbits).W))
    val b = Input(UInt((config.dimN * config.unit.dimK * config.unit.nbits).W))
    val accumulators = Input(UInt((config.dimM * config.dimN * normalizedWidth).W))
    val outValid = Output(Bool())
    val out = Output(UInt((config.dimM * config.dimN * normalizedWidth).W))
    val modeError = Output(Bool())
  })

  private val array = Module(new ComponentReuseArray(config, policy, topology))
  array.io.inValid := io.inValid
  array.io.mode := io.mode
  array.io.a := io.a.asTypeOf(array.io.a)
  array.io.b := io.b.asTypeOf(array.io.b)
  array.io.accumulators := io.accumulators.asTypeOf(array.io.accumulators)
  io.outValid := array.io.outValid
  io.out := array.io.out.asUInt
  io.modeError := array.io.modeError
}

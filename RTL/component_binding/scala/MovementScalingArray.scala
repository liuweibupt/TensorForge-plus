package dotproduct

import chisel3._
import chisel3.util._

class OperandWithMode(val config: ComponentReuseConfig) extends Bundle {
  val data = Vec(config.dimK, UInt(config.nbits.W))
  val mode = UInt(2.W)
}

class MovementScalingArray(
    val config: ComponentArrayConfig,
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
    val outValid = Output(Vec(dimM, Vec(dimN, Bool())))
    val out = Output(Vec(dimM, Vec(dimN, new CanonicalNormalized)))
    val modeError = Output(Bool())
  })

  private def delay[T <: Data](input: T, validIn: Bool, cycles: Int): (T, Bool) = {
    var data = input
    var valid = validIn
    for (_ <- 0 until cycles) {
      // Valid state is reset; payload state is observed only after a valid capture.
      data = RegEnable(data, valid)
      valid = RegNext(valid, false.B)
    }
    data -> valid
  }

  private def payload(row: Int): OperandWithMode = {
    val value = Wire(new OperandWithMode(unit))
    value.data := io.a(row)
    value.mode := io.mode
    value
  }

  private val deliveredA = Wire(Vec(dimM, Vec(dimN, new OperandWithMode(unit))))
  private val deliveredB = Wire(Vec(dimM, Vec(dimN, Vec(unit.dimK, UInt(unit.nbits.W)))))
  private val deliveredAValid = Wire(Vec(dimM, Vec(dimN, Bool())))
  private val deliveredBValid = Wire(Vec(dimM, Vec(dimN, Bool())))

  private def connectBroadcast(): Unit = {
    for (row <- 0 until dimM; column <- 0 until dimN) {
      deliveredA(row)(column) := payload(row)
      deliveredB(row)(column) := io.b(column)
      deliveredAValid(row)(column) := io.inValid
      deliveredBValid(row)(column) := io.inValid
    }
  }

  private def connectMixed(): Unit = {
    for (row <- 0 until dimM) {
      val rowA = delay(payload(row), io.inValid, row)
      for (column <- 0 until dimN) {
        deliveredA(row)(column) := rowA._1
        deliveredAValid(row)(column) := rowA._2
      }
    }
    for (column <- 0 until dimN) {
      var delivery = io.b(column) -> io.inValid
      for (row <- 0 until dimM) {
        deliveredB(row)(column) := delivery._1
        deliveredBValid(row)(column) := delivery._2
        if (row + 1 < dimM) delivery = delay(delivery._1, delivery._2, 1)
      }
    }
  }

  private def connectSystolic(): Unit = {
    for (row <- 0 until dimM) {
      var delivery = delay(payload(row), io.inValid, row)
      for (column <- 0 until dimN) {
        deliveredA(row)(column) := delivery._1
        deliveredAValid(row)(column) := delivery._2
        if (column + 1 < dimN) delivery = delay(delivery._1, delivery._2, 1)
      }
    }
    for (column <- 0 until dimN) {
      var delivery = delay(io.b(column), io.inValid, column)
      for (row <- 0 until dimM) {
        deliveredB(row)(column) := delivery._1
        deliveredBValid(row)(column) := delivery._2
        if (row + 1 < dimM) delivery = delay(delivery._1, delivery._2, 1)
      }
    }
  }

  private def connectGrouped(grouped: GroupedTopology): Unit = {
    val columnGroups = (dimN + grouped.groupColumns - 1) / grouped.groupColumns
    val rowGroups = (dimM + grouped.groupRows - 1) / grouped.groupRows
    for (row <- 0 until dimM) {
      var delivery = delay(payload(row), io.inValid, row / grouped.groupRows)
      for (group <- 0 until columnGroups) {
        val columns = group * grouped.groupColumns until
          ((group + 1) * grouped.groupColumns).min(dimN)
        for (column <- columns) {
          deliveredA(row)(column) := delivery._1
          deliveredAValid(row)(column) := delivery._2
        }
        if (group + 1 < columnGroups) delivery = delay(delivery._1, delivery._2, 1)
      }
    }
    for (column <- 0 until dimN) {
      var delivery = delay(io.b(column), io.inValid, column / grouped.groupColumns)
      for (group <- 0 until rowGroups) {
        val rows = group * grouped.groupRows until ((group + 1) * grouped.groupRows).min(dimM)
        for (row <- rows) {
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

  private val errors = Wire(Vec(dimM, Vec(dimN, Bool())))
  for (row <- 0 until dimM; column <- 0 until dimN) {
    val pe = Module(new ComponentReusePipeline(unit, ComponentReusePolicies.unified))
    pe.suggestName(s"processingElements_${row}_${column}")
    val accumulator = WireDefault(0.U.asTypeOf(new CanonicalNormalized))
    accumulator.isZero := true.B
    pe.io.inValid := deliveredAValid(row)(column) && deliveredBValid(row)(column)
    pe.io.mode := deliveredA(row)(column).mode
    pe.io.a := deliveredA(row)(column).data
    pe.io.b := deliveredB(row)(column)
    pe.io.accumulator := accumulator
    io.outValid(row)(column) := pe.io.outValid
    io.out(row)(column) := pe.io.out
    errors(row)(column) := pe.io.modeError && pe.io.outValid
  }
  io.modeError := errors.asUInt.orR
}

class MovementScalingArrayTop(
    val config: ComponentArrayConfig,
    val topology: MovementTopology,
) extends Module {
  override def desiredName = s"MOVE_ARRAY_${topology.tag}_${config.tag}_UUUU"
  private val normalizedWidth = (new CanonicalNormalized).getWidth
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val mode = Input(UInt(2.W))
    val a = Input(UInt((config.dimM * config.unit.dimK * config.unit.nbits).W))
    val b = Input(UInt((config.dimN * config.unit.dimK * config.unit.nbits).W))
    val outValid = Output(UInt((config.dimM * config.dimN).W))
    val out = Output(UInt((config.dimM * config.dimN * normalizedWidth).W))
    val modeError = Output(Bool())
  })

  private val array = Module(new MovementScalingArray(config, topology))
  array.io.inValid := io.inValid
  array.io.mode := io.mode
  array.io.a := io.a.asTypeOf(array.io.a)
  array.io.b := io.b.asTypeOf(array.io.b)
  io.outValid := array.io.outValid.asUInt
  io.out := array.io.out.asUInt
  io.modeError := array.io.modeError
}

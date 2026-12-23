package dotproduct

import circt.stage.ChiselStage
import chisel3._

object DotProduct extends App {

  def emit(m: => Module): Unit = {
    ChiselStage.emitSystemVerilogFile(
      m,
      Array("--target-dir", "generated"),
      Array("--mlir-disable-threading", "--disable-all-randomization",
        "--lowering-options=disallowLocalVariables,disallowPackedArrays"),
    )
  }

  val intKValues   = Seq(16, 32, 64)
  val intBitWidths = Seq(4, 8, 12)
  val fpKValues    = Seq(16, 32, 64)
  val positWidths  = 4 to 8
  val componentReuseKValues = Seq(16, 32, 64)
  val componentReuseFloat = FloatFormatConfig(nbits = 8, exponentBits = 4)
  val componentArrayShapes = Seq((2, 2), (4, 2))
  val movementScalingShapes = Seq(
    (4, 4),
    (8, 8),
    (16, 16),
    (1, 256),
    (2, 128),
    (4, 64),
    (8, 32),
  )
  val ti16KValues = Seq(8, 16, 32)
  val formatCompare = Seq(
    FloatFormatConfig(nbits = 6, exponentBits = 2),
    FloatFormatConfig(nbits = 6, exponentBits = 3),
    FloatFormatConfig(nbits = 8, exponentBits = 4),
    FloatFormatConfig(nbits = 8, exponentBits = 5),
  )

  val targets = Set("--bitserial-int", "--bitparallel-int", "--bitserial-fp",
    "--posit", "--format-compare", "--component-reuse", "--component-arrays",
    "--movement-scaling-arrays", "--ti16", "--all")
  val filter = args.filterNot(a => a.startsWith("--movement-shape=") ||
    a.startsWith("--movement-topology=")).toSet
  require(filter.nonEmpty && filter.subsetOf(targets), s"Select from: ${targets.toSeq.sorted.mkString(", ")}")
  require(filter.size == args.distinct.length || filter("--movement-scaling-arrays") || filter("--all"),
    "Movement filters require a movement target")
  val doAll  = filter.contains("--all")
  val movementShapeFilters = args.collect {
    case argument if argument.startsWith("--movement-shape=") =>
      argument.stripPrefix("--movement-shape=")
  }.toSet
  val movementTopologyFilters = args.collect {
    case argument if argument.startsWith("--movement-topology=") =>
      argument.stripPrefix("--movement-topology=").toUpperCase
  }.toSet
  val movementShapeTags = movementScalingShapes.map { case (m, n) => s"${m}x${n}" }.toSet
  val movementTopologyTags = MovementScalingTopologies.values.map(_.tag).toSet
  require(
    movementShapeFilters.subsetOf(movementShapeTags),
    s"Unsupported movement shapes: ${movementShapeFilters.diff(movementShapeTags).toSeq.sorted.mkString(",")}",
  )
  require(
    movementTopologyFilters.subsetOf(movementTopologyTags),
    s"Unsupported movement topologies: ${movementTopologyFilters.diff(movementTopologyTags).toSeq.sorted.mkString(",")}",
  )

  if (doAll || filter.contains("--bitserial-int")) {
    for {
      k <- intKValues
      w <- intBitWidths
    } {
      emit(new BS_INT_BITPLANE(IntDotConfig(dimK = k, bitWidth = w)))
      emit(new BS_INT_HYBRID(IntDotConfig(dimK = k, bitWidth = w, planeGroup = 2)))
    }
  }

  if (doAll || filter.contains("--bitparallel-int")) {
    for {
      k <- intKValues
      w <- intBitWidths
    } emit(new BP_INT_MUL(IntDotConfig(dimK = k, bitWidth = w)))
  }

  if (doAll || filter.contains("--bitserial-fp")) {
    for (k <- fpKValues)
      emit(new BS_FP_MULADD(BSFPConfig(dimK = k, mantissaWidth = 11, planeGroup = 2)))
  }

  if (doAll || filter.contains("--posit")) {
    for (nbits <- positWidths) {
      val config = PositDecodeConfig(nbits = nbits, es = 1)
      emit(new POSIT_DEC_PAR(config))
      Seq(1, 2, 4, nbits).distinct.filter(_ <= nbits).foreach { bitsPerCycle =>
        emit(new POSIT_DEC_STREAM(config, bitsPerCycle))
      }
    }
  }

  if (doAll || filter.contains("--format-compare")) {
    emit(new CANON_MUL)
    for (nbits <- formatCompare.map(_.nbits).distinct) {
      val positConfig = PositDecodeConfig(nbits = nbits, es = 1)
      emit(new CANON_DEC_POSIT(positConfig))
      emit(new CANON_DEC_INT(nbits))
      emit(new CANON_PRODUCT_POSIT(positConfig))
      emit(new CANON_PRODUCT_INT(nbits))
    }
    for (floatConfig <- formatCompare) {
      emit(new CANON_DEC_FP(floatConfig))
      emit(new CANON_PRODUCT_FP(floatConfig))
      emit(new CANON_PRODUCT_SHARED(floatConfig))
      emit(new CANON_PRODUCT_DEDICATED(floatConfig))
    }
  }

  if (doAll || filter.contains("--component-reuse")) {
    for {
      dimK <- componentReuseKValues
      policy <- ComponentReusePolicies.stageAndCumulative
    } emit(new ComponentReuseTop(
      ComponentReuseConfig(dimK, componentReuseFloat),
      policy,
    ))
  }

  if (doAll || filter.contains("--component-arrays")) {
    for {
      (dimM, dimN) <- componentArrayShapes
      topology <- MovementTopology.values
      policy <- ComponentReusePolicies.arrayRepresentatives
    } emit(new ComponentReuseArrayTop(
      ComponentArrayConfig(
        dimM,
        dimN,
        ComponentReuseConfig(dimK = 16, floatConfig = componentReuseFloat),
      ),
      policy,
      topology,
    ))
  }

  if (doAll || filter.contains("--movement-scaling-arrays")) {
    for {
      (dimM, dimN) <- movementScalingShapes.filter { case (m, n) =>
        movementShapeFilters.isEmpty || movementShapeFilters.contains(s"${m}x${n}")
      }
      topology <- MovementScalingTopologies.values.filter { topology =>
        movementTopologyFilters.isEmpty || movementTopologyFilters.contains(topology.tag)
      }
    } emit(new MovementScalingArrayTop(
      ComponentArrayConfig(
        dimM,
        dimN,
        ComponentReuseConfig(dimK = 16, floatConfig = componentReuseFloat),
      ),
      topology,
    ))
  }

  if (doAll || filter.contains("--ti16")) {
    for (dimK <- ti16KValues) {
      val config = Ti16DotConfig(dimK)
      emit(new TI16_DOT(config))
      emit(new INT_RANGE_DOT(config))
      emit(new INT_WIDTH_DOT(config))
      emit(new FP16_MANT_DOT(config))
      emit(new FP16_TI16_SHARED(config))
      emit(new FP16_TI16_DEDICATED(config))
    }
  }
}

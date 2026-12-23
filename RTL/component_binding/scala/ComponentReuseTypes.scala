package dotproduct

import chisel3._
import chisel3.util._

object ComponentReuseConst {
  val AlignWidth: Int = CanonicalFormatConst.ProductWidth + 2
  val NormalizedSignificandWidth: Int = CanonicalFormatConst.ProductWidth
  val ProductFractionBits: Int = 2 * (CanonicalFormatConst.SignificandWidth - 1)
  val NormalizedFractionBits: Int = NormalizedSignificandWidth - 1
  val AccumulatorSumWidth: Int = NormalizedSignificandWidth + 3

  def reductionWidth(dimK: Int): Int = AlignWidth + log2Ceil(dimK)
}

case class ComponentReuseConfig(dimK: Int, floatConfig: FloatFormatConfig) {
  require(dimK >= 4 && isPow2(dimK), "dimK must be a power of two and at least four")

  val nbits: Int = floatConfig.nbits
  val reductionWidth: Int = ComponentReuseConst.reductionWidth(dimK)
  val reductionLevels: Int = log2Ceil(dimK)
  val tag: String = s"K${dimK}_${floatConfig.tag}"
}

sealed abstract class ReuseBinding(val tag: String, val copies: Int) {
  def active(mode: UInt, copy: Int): Bool = {
    val invalidMode = mode > CanonicalFormatMode.Integer
    val selected = this match {
      case UnifiedBinding => true.B
      case FamilyBinding if copy == 0 => mode =/= CanonicalFormatMode.Integer
      case FamilyBinding => mode === CanonicalFormatMode.Integer
      case DedicatedBinding => mode === copy.U
    }
    selected || (if (copy == 0) invalidMode else false.B)
  }
}

case object UnifiedBinding extends ReuseBinding("U", 1)
case object FamilyBinding extends ReuseBinding("F", 2)
case object DedicatedBinding extends ReuseBinding("D", 3)

object ReuseBinding {
  val values: Seq[ReuseBinding] = Seq(UnifiedBinding, FamilyBinding, DedicatedBinding)

  def fromTag(tag: String): ReuseBinding = values.find(_.tag == tag).getOrElse {
    throw new IllegalArgumentException(s"unsupported component-binding tag: $tag")
  }
}

case class ComponentReusePolicy(
    align: ReuseBinding,
    reduce: ReuseBinding,
    normalize: ReuseBinding,
    accumulate: ReuseBinding,
) {
  val tag: String = Seq(align, reduce, normalize, accumulate).map(_.tag).mkString
}

object ComponentReusePolicies {
  val dedicated = ComponentReusePolicy(
    DedicatedBinding,
    DedicatedBinding,
    DedicatedBinding,
    DedicatedBinding,
  )
  val family = ComponentReusePolicy(
    FamilyBinding,
    FamilyBinding,
    FamilyBinding,
    FamilyBinding,
  )
  val unified = ComponentReusePolicy(
    UnifiedBinding,
    UnifiedBinding,
    UnifiedBinding,
    UnifiedBinding,
  )

  val stageAndCumulative: Seq[ComponentReusePolicy] = Seq(
    dedicated,
    ComponentReusePolicy(UnifiedBinding, DedicatedBinding, DedicatedBinding, DedicatedBinding),
    ComponentReusePolicy(DedicatedBinding, UnifiedBinding, DedicatedBinding, DedicatedBinding),
    ComponentReusePolicy(DedicatedBinding, DedicatedBinding, UnifiedBinding, DedicatedBinding),
    ComponentReusePolicy(DedicatedBinding, DedicatedBinding, DedicatedBinding, UnifiedBinding),
    ComponentReusePolicy(FamilyBinding, DedicatedBinding, DedicatedBinding, DedicatedBinding),
    ComponentReusePolicy(DedicatedBinding, FamilyBinding, DedicatedBinding, DedicatedBinding),
    ComponentReusePolicy(DedicatedBinding, DedicatedBinding, FamilyBinding, DedicatedBinding),
    ComponentReusePolicy(DedicatedBinding, DedicatedBinding, DedicatedBinding, FamilyBinding),
    ComponentReusePolicy(UnifiedBinding, UnifiedBinding, DedicatedBinding, DedicatedBinding),
    ComponentReusePolicy(UnifiedBinding, UnifiedBinding, UnifiedBinding, DedicatedBinding),
    unified,
    family,
  )

  val arrayRepresentatives: Seq[ComponentReusePolicy] = Seq(unified, family, dedicated)
}

class CanonicalNormalized extends Bundle {
  val sign = Bool()
  val scale = SInt(CanonicalFormatConst.ProductScaleWidth.W)
  val significand = UInt(ComponentReuseConst.NormalizedSignificandWidth.W)
  val isZero = Bool()
  val isSpecial = Bool()
}

class ComponentProductPayload(val config: ComponentReuseConfig) extends Bundle {
  val products = Vec(config.dimK, new CanonicalProduct)
  val mode = UInt(2.W)
  val accumulator = new CanonicalNormalized
  val modeError = Bool()
}

class AlignedPayload(val config: ComponentReuseConfig) extends Bundle {
  val values = Vec(config.dimK, SInt(ComponentReuseConst.AlignWidth.W))
  val baseScale = SInt(CanonicalFormatConst.ProductScaleWidth.W)
  val isSpecial = Bool()
  val mode = UInt(2.W)
  val accumulator = new CanonicalNormalized
  val modeError = Bool()
}

class ReducedPayload(val config: ComponentReuseConfig) extends Bundle {
  val sum = SInt(config.reductionWidth.W)
  val baseScale = SInt(CanonicalFormatConst.ProductScaleWidth.W)
  val isSpecial = Bool()
  val mode = UInt(2.W)
  val accumulator = new CanonicalNormalized
  val modeError = Bool()
}

class NormalizedPayload extends Bundle {
  val dot = new CanonicalNormalized
  val mode = UInt(2.W)
  val accumulator = new CanonicalNormalized
  val modeError = Bool()
}

class AccumulatorIntermediate extends Bundle {
  val sum = SInt(ComponentReuseConst.AccumulatorSumWidth.W)
  val baseScale = SInt(CanonicalFormatConst.ProductScaleWidth.W)
  val isSpecial = Bool()
  val modeError = Bool()
}

class ScaleCandidate extends Bundle {
  val active = Bool()
  val scale = SInt(CanonicalFormatConst.ProductScaleWidth.W)
}

object ComponentReuseMath {
  private val normalizedTopBit = ComponentReuseConst.NormalizedSignificandWidth - 1

  def maxCandidate(left: ScaleCandidate, right: ScaleCandidate): ScaleCandidate = {
    val result = Wire(new ScaleCandidate)
    result.active := left.active || right.active
    result.scale := Mux(!left.active, right.scale, Mux(!right.active, left.scale,
      Mux(left.scale >= right.scale, left.scale, right.scale)))
    result
  }

  def signedMagnitude(value: UInt, sign: Bool, width: Int): SInt = {
    val positive = value.pad(width).asSInt
    Mux(sign, -positive, positive)
  }

  def normalize(
      sum: SInt,
      baseScale: SInt,
      isSpecial: Bool,
      inputFractionBits: Int,
  ): CanonicalNormalized = {
    val result = Wire(new CanonicalNormalized)
    val sign = sum < 0.S
    val magnitude = Mux(sign, -sum, sum).asUInt
    val isZero = !magnitude.orR && !isSpecial
    val inactive = isZero || isSpecial
    val leadingZeros = PriorityEncoder(Reverse(magnitude))
    val msbIndex = (sum.getWidth - 1).U - leadingZeros
    val shiftRight = Mux(msbIndex > normalizedTopBit.U, msbIndex - normalizedTopBit.U, 0.U)
    val shiftLeft = Mux(msbIndex < normalizedTopBit.U, normalizedTopBit.U - msbIndex, 0.U)
    val shifted = Mux(msbIndex > normalizedTopBit.U, magnitude >> shiftRight, magnitude << shiftLeft)
    val adjustedScale = baseScale + msbIndex.zext - inputFractionBits.S

    result.sign := Mux(inactive, false.B, sign)
    result.scale := Mux(inactive, 0.S, adjustedScale)
    result.significand := Mux(inactive, 0.U, shifted(normalizedTopBit, 0))
    result.isZero := isZero
    result.isSpecial := isSpecial
    result
  }

  def alignNormalized(
      value: CanonicalNormalized,
      baseScale: SInt,
  ): SInt = {
    val inactive = value.isZero || value.isSpecial
    val shift = (baseScale - value.scale).asUInt
    val magnitude = Mux(
      inactive || shift >= ComponentReuseConst.NormalizedSignificandWidth.U,
      0.U,
      value.significand >> shift,
    )
    signedMagnitude(magnitude, value.sign, ComponentReuseConst.AccumulatorSumWidth)
  }
}

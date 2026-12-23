package dotproduct

import chisel3._
import chisel3.util._
import DotProductUtils._

/*
 * Floating-point bit-serial significand pipeline.
 *
 * This keeps TensorForge's floating decode, product-to-FP32 conversion, FP32
 * adder tree, C add, and output conversion from MUL_ADD_HP, but replaces the
 * 11x11 significand multipliers with a bit-plane AND/popcount-free shift-add
 * multiplier. It is therefore a mantissa bit-serial datapath embedded in the
 * same floating-point tensor-core pipeline, not a temporal multi-cycle core.
 */
case class BSFPConfig(dimK: Int = 16, mantissaWidth: Int = 11, planeGroup: Int = 2) {
  require(isPow2(dimK), "dimK must be a power of 2")
  require(mantissaWidth == 11, "TensorForge FP16/BF16/TF32 path uses 11-bit aligned significands")
  require(planeGroup > 0, "planeGroup must be positive")
  val base = MUL_ADD_HPConfig(dimK = dimK)
}

object BitSerialFloatMath {
  case class ProductConfig(width: Int, planeGroup: Int) {
    val productWidth: Int = 2 * width
  }

  case class Operands(a: UInt, b: UInt)
  case class PlaneGroup(aBit: Int, bBase: Int)
  case class BitCoord(aBit: Int, bBit: Int)

  def product(a: UInt, b: UInt, config: ProductConfig): UInt = {
    IntDotMath.sumUIntTerms(groupedTerms(Operands(a, b), config), config.productWidth)
  }

  private def groupedTerms(operands: Operands, config: ProductConfig): Seq[UInt] = {
    for {
      aBit <- 0 until config.width
      bBase <- 0 until config.width by config.planeGroup
    } yield groupTerm(operands, PlaneGroup(aBit, bBase), config)
  }

  private def groupTerm(operands: Operands, group: PlaneGroup, config: ProductConfig): UInt = {
    val bRange = group.bBase until math.min(config.width, group.bBase + config.planeGroup)
    val partials = bRange.map { bBit =>
      bitTerm(operands, BitCoord(group.aBit, bBit), config.productWidth)
    }
    IntDotMath.sumUIntTerms(partials, config.productWidth)
  }

  private def bitTerm(operands: Operands, coord: BitCoord, productWidth: Int): UInt = {
    val bitProduct = operands.a(coord.aBit) & operands.b(coord.bBit)
    val shifted = bitProduct.asUInt << (coord.aBit + coord.bBit)
    shifted.pad(productWidth)(productWidth - 1, 0)
  }
}

class BS_FP_MULADD_s2(val config: BSFPConfig) extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new MUL_ADD_HP_s1_to_s2(config.base)))
    val out = Decoupled(new MUL_ADD_HP_s2b_bundle(config.base))
  })

  val s2a     = Wire(Decoupled(new MUL_ADD_HP_s2a_bundle(config.base)))
  val s2aPipe = s2a.handshakePipeIf(true)
  val productConfig = BitSerialFloatMath.ProductConfig(config.mantissaWidth, config.planeGroup)

  for (i <- 0 until config.dimK) {
    val prep = Module(new ProductToFP32Stage1)
    prep.io.sign    := io.in.bits.products.signs(i)
    prep.io.exp     := io.in.bits.products.expSum(i)
    prep.io.product := BitSerialFloatMath.product(
      io.in.bits.products.sigA(i),
      io.in.bits.products.sigB(i),
      productConfig,
    )
    prep.io.isZero := io.in.bits.products.isZero(i)
    prep.io.isNaN  := io.in.bits.products.isNaN(i)
    prep.io.isInf  := io.in.bits.products.isInf(i)

    s2a.bits.signedProds(i) := prep.io.signedProd
    s2a.bits.prodExps(i)    := prep.io.adjExp
    s2a.bits.prodFlags(i)   := prep.io.flags
  }

  io.in.ready         := s2a.ready
  s2a.valid           := io.in.valid
  s2a.bits.c          := io.in.bits.c
  s2a.bits.accType    := io.in.bits.accType
  s2a.bits.globalFlags := io.in.bits.globalFlags

  val s2b     = Wire(Decoupled(new MUL_ADD_HP_s2b_bundle(config.base)))
  val s2bPipe = s2b.handshakePipeIf(true)

  for (i <- 0 until config.dimK) {
    val norm = Module(new Normalization(9, FP32ArithConst.p2fSumWidth, FP32ArithConst.p2fFracLen))
    norm.io.exp         := s2aPipe.bits.prodExps(i)
    norm.io.sum         := s2aPipe.bits.signedProds(i)
    norm.io.globalFlags := s2aPipe.bits.prodFlags(i)
    norm.io.isFP16      := false.B
    s2b.bits.values(i)  := norm.io.result
  }

  s2aPipe.ready       := s2b.ready
  s2b.valid           := s2aPipe.valid
  s2b.bits.c          := s2aPipe.bits.c
  s2b.bits.accType    := s2aPipe.bits.accType
  s2b.bits.globalFlags := s2aPipe.bits.globalFlags

  io.out <> s2bPipe
}

class BS_FP_MULADD(val config: BSFPConfig = BSFPConfig()) extends Module {
  override def desiredName = s"BS_FP_MULADD_k${config.dimK}_m${config.mantissaWidth}_p${config.planeGroup}"

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new MUL_ADD_HPInput(config.base)))
    val out = Decoupled(new MUL_ADD_HPOutput(config.base))
  })

  val s1   = Module(new MUL_ADD_HP_s1(config.base))
  val s2   = Module(new BS_FP_MULADD_s2(config))
  val tree = Module(new MUL_ADD_HP_tree(config.base))

  s1.io.in   <> io.in
  s2.io.in   <> s1.io.out
  tree.io.in <> s2.io.out
  io.out     <> tree.io.out
}

// Shared decoupled pipeline helpers and the floating-point add path.
object DotProductUtils {
  implicit class DecoupledPipe[T <: Data](val decoupledBundle: DecoupledIO[T]) extends AnyVal {
    def handshakePipeIf(en: Boolean): DecoupledIO[T] = {
      if (en) {
        val out    = Wire(Decoupled(chiselTypeOf(decoupledBundle.bits)))
        val rValid = RegInit(false.B)
        val rBits  = Reg(chiselTypeOf(decoupledBundle.bits))
        decoupledBundle.ready  := !rValid || out.ready
        out.valid              := rValid
        out.bits               := rBits
        when(decoupledBundle.fire) {
          rBits  := decoupledBundle.bits
          rValid := true.B
        } .elsewhen(out.fire) {
          rValid := false.B
        }
        out
      } else {
        decoupledBundle
      }
    }
  }

  implicit class SIntOps(val x: SInt) extends AnyVal {
    def sextTo(width: Int): SInt = {
      val xWidth = x.getWidth
      if (xWidth >= width) {
        x
      } else {
        Cat(Fill(width - xWidth, x(xWidth - 1)), x).asSInt
      }
    }
  }

}

object FP16{
  val qNaN = "h7FFF".U(16.W)
  val pINF = "h7C00".U(16.W)
  val nINF = "hFC00".U(16.W)
}

object FP32{
  val qNaN = "h7FFFFFFF".U(32.W)
  val pINF = "h7F800000".U(32.W)
  val nINF = "hFF800000".U(32.W)
}

class GlobalFlags extends Bundle {
  val qNaN = Bool()
  val pINF = Bool()
  val nINF = Bool()
}

class RawFloat(val expWidth: Int, val sigWidth: Int) extends Bundle {
  val sign   = Bool()
  val exp    = SInt((expWidth + 1).W)
  val sig    = UInt(sigWidth.W)
  val isZero = Bool()
  val isInf  = Bool()
  val isNaN  = Bool()
}

object RawFloat {
  def apply(x: UInt, expWidth: Int, sigWidth: Int): RawFloat = {
    val rf         = Wire(new RawFloat(expWidth, sigWidth))
    val bias       = (1 << (expWidth - 1)) - 1
    val rawExp     = x(expWidth + sigWidth - 2, sigWidth - 1)
    val expIsZero  = !rawExp.orR
    val exp        = Mux( expIsZero, 1.U, rawExp).zext - bias.S
    val mant       = x(sigWidth - 2, 0)
    val sig        = Cat(!expIsZero, mant)

    rf.sign   := x(expWidth + sigWidth - 1)
    rf.exp    := exp
    rf.sig    := sig
    rf.isZero := expIsZero   && !mant.orR
    rf.isInf  := rawExp.andR && !mant.orR
    rf.isNaN  := rawExp.andR &&  mant.orR
    rf
  }
}

class Normalization(expLen: Int, sumLen: Int, fracLen: Int) extends Module{
  val io = IO(new Bundle{
    val exp         = Input(SInt(expLen.W))
    val sum         = Input(SInt(sumLen.W))
    val globalFlags = Input(new GlobalFlags)
    val isFP16      = Input(Bool())
    val result      = Output(UInt(32.W))
  })

  val exp         = io.exp
  val sum         = io.sum
  val globalFlags = io.globalFlags
  val isFP16      = io.isFP16

  val sign   = sum < 0.S
  val sumAbs = Mux(sign, -sum, sum).asUInt
  val isZero = !sumAbs.orR

  val leadingZeros  = Mux(isZero, (sumLen - 1).U, PriorityEncoder(Reverse(sumAbs)))
  val sumNormalized = sumAbs << leadingZeros
  val fracOffset    = (sumLen - 1).S - fracLen.S

  val expBiased_fp32   = exp -& leadingZeros.zext +& 127.S +& fracOffset
  val isOverflow_fp32  = expBiased_fp32 >= 255.S
  val isSubnormal_fp32 = expBiased_fp32 <= 0.S

  val subnormShift_fp32     = (1.S - expBiased_fp32).asUInt
  val subnormBits_fp32      = Mux(subnormShift_fp32 >= sumLen.U, 0.U, sumNormalized >> subnormShift_fp32)
  val mantShift_fp32 = sumLen - 1 - 23
  val mantissa_subnorm_fp32 = (if (mantShift_fp32 >= 0) subnormBits_fp32 >> mantShift_fp32 else subnormBits_fp32 << (-mantShift_fp32))(22, 0)
  val mantissa_normal_fp32  = (if (mantShift_fp32 >= 0) sumNormalized >> mantShift_fp32 else sumNormalized << (-mantShift_fp32))(22, 0)

  val expFinal_fp32 = MuxCase(expBiased_fp32.asUInt(7, 0), Seq(
    isZero            -> 0.U,
    isOverflow_fp32   -> 255.U,
    isSubnormal_fp32  -> 0.U
  ))
  val sigFinal_fp32 = MuxCase(mantissa_normal_fp32, Seq(
    isZero            -> 0.U,
    isOverflow_fp32   -> 0.U,
    isSubnormal_fp32  -> mantissa_subnorm_fp32
  ))

  val result_fp32 = Cat(sign, expFinal_fp32, sigFinal_fp32)

  val expBiased_fp16   = exp -& leadingZeros.zext +& 15.S +& fracOffset
  val isOverflow_fp16  = expBiased_fp16 >= 31.S
  val isSubnormal_fp16 = expBiased_fp16 <= 0.S

  val subnormShift_fp16 = (1.S - expBiased_fp16).asUInt
  val subnormBits_fp16  = Mux(subnormShift_fp16 >= sumLen.U, 0.U, sumNormalized >> subnormShift_fp16)

  val mantShift_fp16 = sumLen - 1 - 10
  val roundShift_fp16 = sumLen - 1 - 10 - 1
  val mantissa_subnorm_fp16_raw = (if (mantShift_fp16 >= 0) subnormBits_fp16 >> mantShift_fp16 else subnormBits_fp16 << (-mantShift_fp16))(9, 0)
  val roundBit_subnorm_fp16     = if (roundShift_fp16 >= 0) (subnormBits_fp16 >> roundShift_fp16)(0) else 0.U(1.W)
  val stickyBits_subnorm_fp16   = if (roundShift_fp16 >= 0) (subnormBits_fp16 & ((1.U << roundShift_fp16) - 1.U)).orR else false.B

  val roundUp_subnorm_fp16          = roundBit_subnorm_fp16.asBool && (stickyBits_subnorm_fp16 || mantissa_subnorm_fp16_raw(0))
  val mantissa_subnorm_fp16_rounded = mantissa_subnorm_fp16_raw +& roundUp_subnorm_fp16
  val subnormOverflow_fp16          = mantissa_subnorm_fp16_rounded > 0x3FF.U
  val mantissa_subnorm_fp16         = Mux(subnormOverflow_fp16, 0.U, mantissa_subnorm_fp16_rounded(9, 0))
  val exp_subnorm_fp16              = Mux(subnormOverflow_fp16, 1.U, 0.U)

  val mantissa_normal_fp16_raw = (if (mantShift_fp16 >= 0) sumNormalized >> mantShift_fp16 else sumNormalized << (-mantShift_fp16))(9, 0)
  val roundBit_normal_fp16     = if (roundShift_fp16 >= 0) (sumNormalized >> roundShift_fp16)(0) else 0.U(1.W)
  val stickyBits_normal_fp16   = if (roundShift_fp16 >= 0) (sumNormalized & ((1.U << roundShift_fp16) - 1.U)).orR else false.B

  val roundUp_normal_fp16           = roundBit_normal_fp16.asBool && (stickyBits_normal_fp16 || mantissa_normal_fp16_raw(0))
  val mantissa_normal_fp16_rounded  = mantissa_normal_fp16_raw +& roundUp_normal_fp16
  val normalOverflow_fp16           = mantissa_normal_fp16_rounded > 0x3FF.U
  val mantissa_normal_fp16          = Mux(normalOverflow_fp16, 0.U, mantissa_normal_fp16_rounded(9, 0))
  val exp_normal_fp16               = expBiased_fp16 + normalOverflow_fp16.asUInt.zext
  val isOverflow_after_round_fp16   = exp_normal_fp16 >= 31.S

  val expFinal_fp16 = MuxCase(exp_normal_fp16.asUInt, Seq(
    (isOverflow_fp16 || isOverflow_after_round_fp16)    -> 31.U,
    isZero                                              -> 0.U,
    isSubnormal_fp16                                    -> exp_subnorm_fp16
  ))
  val sigFinal_fp16 = MuxCase(mantissa_normal_fp16, Seq(
    (isOverflow_fp16 || isOverflow_after_round_fp16)    -> 0.U,
    isZero                                              -> 0.U,
    isSubnormal_fp16                                    -> mantissa_subnorm_fp16
  ))

  val result_fp16 = Cat(0.U(16.W), sign, expFinal_fp16(4, 0), sigFinal_fp16)

  val normalResult = Mux(isFP16, result_fp16, result_fp32)

  io.result := MuxCase(normalResult, Seq(
    (globalFlags.qNaN &&  isFP16) -> Cat(0.U(16.W), FP16.qNaN),
    (globalFlags.pINF &&  isFP16) -> Cat(0.U(16.W), FP16.pINF),
    (globalFlags.nINF &&  isFP16) -> Cat(0.U(16.W), FP16.nINF),
    (globalFlags.qNaN && !isFP16) -> FP32.qNaN,
    (globalFlags.pINF && !isFP16) -> FP32.pINF,
    (globalFlags.nINF && !isFP16) -> FP32.nINF
  ))
}

// Width constants for inter-stage bundles
object FP32ArithConst {
  val addSumWidth  = 28  // FP32AddStage1 output sum width
  val addFracLen   = 25  // Normalization fracLen for FP32 add
  val p2fSumWidth  = 23  // ProductToFP32Stage1 output sum width
  val p2fFracLen   = 20  // Normalization fracLen for product-to-FP32

}

// ==================== FP32AddStage1 ====================
// Combinational: decode two FP32, align, add. Output (sum, maxExp, flags).
// Parent applies Normalization(9, 28, 25) in a separate pipeline stage.
class FP32AddStage1 extends Module {
  val io = IO(new Bundle {
    val a      = Input(UInt(32.W))
    val b      = Input(UInt(32.W))
    val sum    = Output(SInt(FP32ArithConst.addSumWidth.W))
    val maxExp = Output(SInt(9.W))
    val flags  = Output(new GlobalFlags)
  })

  val rfA = RawFloat(io.a, 8, 24)
  val rfB = RawFloat(io.b, 8, 24)

  val hasNaN = rfA.isNaN || rfB.isNaN ||
               (rfA.isInf && rfB.isInf && (rfA.sign =/= rfB.sign))
  val hasPInf = !hasNaN && ((rfA.isInf && !rfA.sign) || (rfB.isInf && !rfB.sign))
  val hasNInf = !hasNaN && ((rfA.isInf &&  rfA.sign) || (rfB.isInf &&  rfB.sign))

  io.flags.qNaN := hasNaN
  io.flags.pINF := hasPInf
  io.flags.nINF := hasNInf

  val maxExp = Mux(rfA.exp > rfB.exp, rfA.exp, rfB.exp)
  io.maxExp := maxExp

  val shiftA = (maxExp - rfA.exp).asUInt
  val shiftB = (maxExp - rfB.exp).asUInt

  val aSigExt = Cat(rfA.sig, 0.U(2.W))  // 26 bits
  val bSigExt = Cat(rfB.sig, 0.U(2.W))

  val alignedA = Mux(rfA.isZero, 0.U, aSigExt >> shiftA)
  val alignedB = Mux(rfB.isZero, 0.U, bSigExt >> shiftB)

  val signedA = Mux(rfA.sign, -(alignedA.zext), alignedA.zext)
  val signedB = Mux(rfB.sign, -(alignedB.zext), alignedB.zext)

  io.sum := (signedA +& signedB).asSInt
}

// ==================== ProductToFP32Stage1 ====================
// Combinational: convert raw product to signed representation + flags.
// Parent applies Normalization(9, 23, 20) in a separate pipeline stage.
class ProductToFP32Stage1 extends Module {
  val io = IO(new Bundle {
    val sign       = Input(Bool())
    val exp        = Input(SInt(9.W))
    val product    = Input(UInt(22.W))
    val isZero     = Input(Bool())
    val isNaN      = Input(Bool())
    val isInf      = Input(Bool())
    val signedProd = Output(SInt(FP32ArithConst.p2fSumWidth.W))
    val adjExp     = Output(SInt(9.W))
    val flags      = Output(new GlobalFlags)
  })

  io.flags.qNaN := io.isNaN
  io.flags.pINF := !io.isNaN && io.isInf && !io.sign
  io.flags.nINF := !io.isNaN && io.isInf &&  io.sign

  io.signedProd := Mux(io.sign, -(io.product.zext), io.product.zext)
  io.adjExp     := Mux(io.isZero, (-256).S(9.W), io.exp)
}

case class MUL_ADD_HPConfig(dimK: Int = 16) {
  require(isPow2(dimK), "dimK must be a power of 2")
  val numTreeLevels: Int = log2Ceil(dimK)
}

class MUL_ADD_HPInput(val config: MUL_ADD_HPConfig) extends Bundle {
  val vecA     = Vec(config.dimK, UInt(16.W))
  val vecB     = Vec(config.dimK, UInt(16.W))
  val dataType = UInt(2.W)
  val c        = UInt(32.W)
  val accType  = UInt(1.W)
}

class MUL_ADD_HPOutput(val config: MUL_ADD_HPConfig) extends Bundle {
  val result = UInt(32.W)
}

// ==================== S1: Decode ====================

class MUL_ADD_HP_DecodedProducts(val config: MUL_ADD_HPConfig) extends Bundle {
  val expSum = Vec(config.dimK, SInt(9.W))
  val signs  = Vec(config.dimK, Bool())
  val sigA   = Vec(config.dimK, UInt(11.W))
  val sigB   = Vec(config.dimK, UInt(11.W))
  val isZero = Vec(config.dimK, Bool())
  val isNaN  = Vec(config.dimK, Bool())
  val isInf  = Vec(config.dimK, Bool())
}

class MUL_ADD_HP_s1_to_s2(val config: MUL_ADD_HPConfig) extends Bundle {
  val products    = new MUL_ADD_HP_DecodedProducts(config)
  val c           = UInt(32.W)
  val accType     = UInt(1.W)
  val globalFlags = new GlobalFlags
}

class MUL_ADD_HP_s1(val config: MUL_ADD_HPConfig) extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new MUL_ADD_HPInput(config)))
    val out = Decoupled(new MUL_ADD_HP_s1_to_s2(config))
  })

  val vecA     = io.in.bits.vecA
  val vecB     = io.in.bits.vecB
  val dataType = io.in.bits.dataType
  val c        = io.in.bits.c
  val accType  = io.in.bits.accType

  val rfA = Wire(Vec(config.dimK, new RawFloat(8, 11)))
  val rfB = Wire(Vec(config.dimK, new RawFloat(8, 11)))

  val products    = Wire(new MUL_ADD_HP_DecodedProducts(config))
  val globalFlags = Wire(new GlobalFlags)

  val halfK = config.dimK / 2

  for (i <- 0 until halfK) {
    val rfA_TF32_1 = RawFloat(Cat(vecA(2*i+1), vecA(2*i)(15, 13)), 8, 11)
    val rfB_TF32_1 = RawFloat(Cat(vecB(2*i+1), vecB(2*i)(15, 13)), 8, 11)
    val rfA_FP16_1 = RawFloat(vecA(i),         5, 11)
    val rfB_FP16_1 = RawFloat(vecB(i),         5, 11)
    val rfA_FP16_2 = RawFloat(vecA(i + halfK), 5, 11)
    val rfB_FP16_2 = RawFloat(vecB(i + halfK), 5, 11)
    val rfA_BF16_1 = RawFloat(vecA(i),         8, 8)
    val rfB_BF16_1 = RawFloat(vecB(i),         8, 8)
    val rfA_BF16_2 = RawFloat(vecA(i + halfK), 8, 8)
    val rfB_BF16_2 = RawFloat(vecB(i + halfK), 8, 8)

    rfA(i).sign := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfA_TF32_1.sign, 1.U -> rfA_FP16_1.sign, 2.U -> rfA_BF16_1.sign))
    rfA(i).exp := MuxLookup(dataType, (-128).S)(Seq(
      0.U -> rfA_TF32_1.exp, 1.U -> rfA_FP16_1.exp.sextTo(8), 2.U -> rfA_BF16_1.exp))
    rfA(i).sig := MuxLookup(dataType, 0.U)(Seq(
      0.U -> rfA_TF32_1.sig, 1.U -> rfA_FP16_1.sig, 2.U -> Cat(rfA_BF16_1.sig, 0.U(3.W))))
    rfA(i).isZero := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfA_TF32_1.isZero, 1.U -> rfA_FP16_1.isZero, 2.U -> rfA_BF16_1.isZero))
    rfA(i).isInf := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfA_TF32_1.isInf, 1.U -> rfA_FP16_1.isInf, 2.U -> rfA_BF16_1.isInf))
    rfA(i).isNaN := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfA_TF32_1.isNaN, 1.U -> rfA_FP16_1.isNaN, 2.U -> rfA_BF16_1.isNaN))

    rfA(i + halfK).sign := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfA_FP16_2.sign, 2.U -> rfA_BF16_2.sign))
    rfA(i + halfK).exp := MuxLookup(dataType, (-128).S)(Seq(
      1.U -> rfA_FP16_2.exp.sextTo(8), 2.U -> rfA_BF16_2.exp))
    rfA(i + halfK).sig := MuxLookup(dataType, 0.U)(Seq(
      1.U -> rfA_FP16_2.sig, 2.U -> Cat(rfA_BF16_2.sig, 0.U(3.W))))
    rfA(i + halfK).isZero := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfA_FP16_2.isZero, 2.U -> rfA_BF16_2.isZero))
    rfA(i + halfK).isInf := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfA_FP16_2.isInf, 2.U -> rfA_BF16_2.isInf))
    rfA(i + halfK).isNaN := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfA_FP16_2.isNaN, 2.U -> rfA_BF16_2.isNaN))

    rfB(i).sign := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfB_TF32_1.sign, 1.U -> rfB_FP16_1.sign, 2.U -> rfB_BF16_1.sign))
    rfB(i).exp := MuxLookup(dataType, (-128).S)(Seq(
      0.U -> rfB_TF32_1.exp, 1.U -> rfB_FP16_1.exp.sextTo(8), 2.U -> rfB_BF16_1.exp))
    rfB(i).sig := MuxLookup(dataType, 0.U)(Seq(
      0.U -> rfB_TF32_1.sig, 1.U -> rfB_FP16_1.sig, 2.U -> Cat(rfB_BF16_1.sig, 0.U(3.W))))
    rfB(i).isZero := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfB_TF32_1.isZero, 1.U -> rfB_FP16_1.isZero, 2.U -> rfB_BF16_1.isZero))
    rfB(i).isInf := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfB_TF32_1.isInf, 1.U -> rfB_FP16_1.isInf, 2.U -> rfB_BF16_1.isInf))
    rfB(i).isNaN := MuxLookup(dataType, false.B)(Seq(
      0.U -> rfB_TF32_1.isNaN, 1.U -> rfB_FP16_1.isNaN, 2.U -> rfB_BF16_1.isNaN))

    rfB(i + halfK).sign := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfB_FP16_2.sign, 2.U -> rfB_BF16_2.sign))
    rfB(i + halfK).exp := MuxLookup(dataType, (-128).S)(Seq(
      1.U -> rfB_FP16_2.exp.sextTo(8), 2.U -> rfB_BF16_2.exp))
    rfB(i + halfK).sig := MuxLookup(dataType, 0.U)(Seq(
      1.U -> rfB_FP16_2.sig, 2.U -> Cat(rfB_BF16_2.sig, 0.U(3.W))))
    rfB(i + halfK).isZero := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfB_FP16_2.isZero, 2.U -> rfB_BF16_2.isZero))
    rfB(i + halfK).isInf := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfB_FP16_2.isInf, 2.U -> rfB_BF16_2.isInf))
    rfB(i + halfK).isNaN := MuxLookup(dataType, false.B)(Seq(
      1.U -> rfB_FP16_2.isNaN, 2.U -> rfB_BF16_2.isNaN))
  }

  val productNaNs  = Wire(Vec(config.dimK, Bool()))
  val productPINFs = Wire(Vec(config.dimK, Bool()))
  val productNINFs = Wire(Vec(config.dimK, Bool()))

  for (i <- 0 until config.dimK) {
    val a = rfA(i); val b = rfB(i)
    val isZero       = a.isZero || b.isZero
    val productSign  = a.sign ^ b.sign
    val zeroTimesInf = (a.isZero && b.isInf) || (a.isInf && b.isZero)

    productNaNs(i)  := a.isNaN || b.isNaN || zeroTimesInf
    productPINFs(i) := !productNaNs(i) && (a.isInf || b.isInf) && !productSign
    productNINFs(i) := !productNaNs(i) && (a.isInf || b.isInf) &&  productSign

    products.expSum(i) := Mux(isZero, (-256).S(9.W), (a.exp +& b.exp).sextTo(9))
    products.signs(i)  := productSign
    products.sigA(i)   := a.sig
    products.sigB(i)   := b.sig
    products.isZero(i) := isZero
    products.isNaN(i)  := productNaNs(i)
    products.isInf(i)  := a.isInf || b.isInf
  }

  val hasNaN_products  = productNaNs.reduce(_ || _)
  val hasPINF_products = productPINFs.reduce(_ || _)
  val hasNINF_products = productNINFs.reduce(_ || _)

  val rfC_FP16 = RawFloat(c(15, 0), 5, 11)
  val rfC_FP32 = RawFloat(c, 8, 24)
  val cIsNaN  = Mux(accType.asBool, rfC_FP32.isNaN,  rfC_FP16.isNaN)
  val cIsInf  = Mux(accType.asBool, rfC_FP32.isInf,  rfC_FP16.isInf)
  val cSign   = Mux(accType.asBool, rfC_FP32.sign,   rfC_FP16.sign)

  val hasNaN  = hasNaN_products  || cIsNaN
  val hasPINF = hasPINF_products || (cIsInf && !cSign)
  val hasNINF = hasNINF_products || (cIsInf &&  cSign)

  globalFlags.qNaN := hasNaN || (hasPINF && hasNINF)
  globalFlags.pINF := !globalFlags.qNaN && hasPINF
  globalFlags.nINF := !globalFlags.qNaN && hasNINF

  val s1     = Wire(Decoupled(new MUL_ADD_HP_s1_to_s2(config)))
  val s1Pipe = s1.handshakePipeIf(true)

  io.in.ready         := s1.ready
  s1.valid            := io.in.valid
  s1.bits.products    := products
  s1.bits.c           := c
  s1.bits.accType     := accType
  s1.bits.globalFlags := globalFlags

  io.out <> s1Pipe
}

// ==================== S2: Multiply + ProductToFP32 (2 stages) ====================

class MUL_ADD_HP_s2a_bundle(val config: MUL_ADD_HPConfig) extends Bundle {
  val signedProds = Vec(config.dimK, SInt(FP32ArithConst.p2fSumWidth.W))
  val prodExps    = Vec(config.dimK, SInt(9.W))
  val prodFlags   = Vec(config.dimK, new GlobalFlags)
  val c           = UInt(32.W)
  val accType     = UInt(1.W)
  val globalFlags = new GlobalFlags
}

class MUL_ADD_HP_s2b_bundle(val config: MUL_ADD_HPConfig) extends Bundle {
  val values      = Vec(config.dimK, UInt(32.W))
  val c           = UInt(32.W)
  val accType     = UInt(1.W)
  val globalFlags = new GlobalFlags
}

// ==================== Tree + AddC + Output (2 stages per adder) ====================

class MUL_ADD_HP_tree_align_bundle(numAdders: Int) extends Bundle {
  val sums       = Vec(numAdders, SInt(FP32ArithConst.addSumWidth.W))
  val maxExps    = Vec(numAdders, SInt(9.W))
  val adderFlags = Vec(numAdders, new GlobalFlags)
  val c           = UInt(32.W)
  val accType     = UInt(1.W)
  val globalFlags = new GlobalFlags
}

class MUL_ADD_HP_tree_values_bundle(numValues: Int) extends Bundle {
  val values      = Vec(numValues, UInt(32.W))
  val c           = UInt(32.W)
  val accType     = UInt(1.W)
  val globalFlags = new GlobalFlags
}

class MUL_ADD_HP_addC_align_bundle extends Bundle {
  val sum        = SInt(FP32ArithConst.addSumWidth.W)
  val maxExp     = SInt(9.W)
  val adderFlags = new GlobalFlags
  val accType     = UInt(1.W)
  val globalFlags = new GlobalFlags
}

class MUL_ADD_HP_tree(val config: MUL_ADD_HPConfig) extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new MUL_ADD_HP_s2b_bundle(config)))
    val out = Decoupled(new MUL_ADD_HPOutput(config))
  })

  val numLevels = config.numTreeLevels

  // --- Adder tree: 2 pipe stages per level ---
  val alignPipes = Seq.tabulate(numLevels) { level =>
    val n = config.dimK >> (level + 1)
    Wire(Decoupled(new MUL_ADD_HP_tree_align_bundle(n)))
  }
  val alignPipesPiped = alignPipes.map(_.handshakePipeIf(true))

  val valuePipes = Seq.tabulate(numLevels) { level =>
    val n = config.dimK >> (level + 1)
    Wire(Decoupled(new MUL_ADD_HP_tree_values_bundle(n)))
  }
  val valuePipesPiped = valuePipes.map(_.handshakePipeIf(true))

  for (level <- 0 until numLevels) {
    val numAdders = config.dimK >> (level + 1)

    // Stage A: FP32AddStage1 per pair
    for (i <- 0 until numAdders) {
      val adder = Module(new FP32AddStage1)
      if (level == 0) {
        adder.io.a := io.in.bits.values(2*i)
        adder.io.b := io.in.bits.values(2*i + 1)
      } else {
        adder.io.a := valuePipesPiped(level - 1).bits.values(2*i)
        adder.io.b := valuePipesPiped(level - 1).bits.values(2*i + 1)
      }
      alignPipes(level).bits.sums(i)       := adder.io.sum
      alignPipes(level).bits.maxExps(i)    := adder.io.maxExp
      alignPipes(level).bits.adderFlags(i) := adder.io.flags
    }

    if (level == 0) {
      io.in.ready                       := alignPipes(level).ready
      alignPipes(level).valid            := io.in.valid
      alignPipes(level).bits.c           := io.in.bits.c
      alignPipes(level).bits.accType     := io.in.bits.accType
      alignPipes(level).bits.globalFlags := io.in.bits.globalFlags
    } else {
      valuePipesPiped(level - 1).ready   := alignPipes(level).ready
      alignPipes(level).valid            := valuePipesPiped(level - 1).valid
      alignPipes(level).bits.c           := valuePipesPiped(level - 1).bits.c
      alignPipes(level).bits.accType     := valuePipesPiped(level - 1).bits.accType
      alignPipes(level).bits.globalFlags := valuePipesPiped(level - 1).bits.globalFlags
    }

    // Stage B: Normalization per adder
    for (i <- 0 until numAdders) {
      val norm = Module(new Normalization(9, FP32ArithConst.addSumWidth, FP32ArithConst.addFracLen))
      norm.io.exp         := alignPipesPiped(level).bits.maxExps(i)
      norm.io.sum         := alignPipesPiped(level).bits.sums(i)
      norm.io.globalFlags := alignPipesPiped(level).bits.adderFlags(i)
      norm.io.isFP16      := false.B

      valuePipes(level).bits.values(i) := norm.io.result
    }

    alignPipesPiped(level).ready       := valuePipes(level).ready
    valuePipes(level).valid            := alignPipesPiped(level).valid
    valuePipes(level).bits.c           := alignPipesPiped(level).bits.c
    valuePipes(level).bits.accType     := alignPipesPiped(level).bits.accType
    valuePipes(level).bits.globalFlags := alignPipesPiped(level).bits.globalFlags
  }

  // --- Add C: 2 stages ---
  val treeOut = valuePipesPiped(numLevels - 1)

  // Convert C to FP32
  val rfC_FP16 = RawFloat(treeOut.bits.c(15, 0), 5, 11)
  val isFP16Acc = !treeOut.bits.accType.asBool
  val fp16ExpBiased = rfC_FP16.exp +& 127.S
  val fp16Mant      = rfC_FP16.sig(9, 0)
  val cFP16asFP32   = Cat(rfC_FP16.sign,
                          Mux(rfC_FP16.isZero, 0.U(8.W),
                            Mux(rfC_FP16.isNaN || rfC_FP16.isInf, 255.U(8.W),
                              fp16ExpBiased.asUInt(7, 0))),
                          Mux(rfC_FP16.isZero, 0.U(23.W),
                            Cat(fp16Mant, 0.U(13.W))))
  val cAsFP32 = Mux(isFP16Acc, cFP16asFP32, treeOut.bits.c)

  // AddC stage A
  val addC = Module(new FP32AddStage1)
  addC.io.a := treeOut.bits.values(0)
  addC.io.b := cAsFP32

  val addCAlign     = Wire(Decoupled(new MUL_ADD_HP_addC_align_bundle))
  val addCAlignPipe = addCAlign.handshakePipeIf(true)

  addCAlign.bits.sum        := addC.io.sum
  addCAlign.bits.maxExp     := addC.io.maxExp
  addCAlign.bits.adderFlags := addC.io.flags
  addCAlign.bits.accType     := treeOut.bits.accType
  addCAlign.bits.globalFlags := treeOut.bits.globalFlags

  treeOut.ready    := addCAlign.ready
  addCAlign.valid  := treeOut.valid

  // AddC stage B + output
  val normC = Module(new Normalization(9, FP32ArithConst.addSumWidth, FP32ArithConst.addFracLen))
  normC.io.exp         := addCAlignPipe.bits.maxExp
  normC.io.sum         := addCAlignPipe.bits.sum
  normC.io.globalFlags := addCAlignPipe.bits.adderFlags
  normC.io.isFP16      := false.B

  val isFP16Out = !addCAlignPipe.bits.accType.asBool
  val rawResult = normC.io.result

  // FP16 conversion
  val rfResult = RawFloat(rawResult, 8, 24)
  val signedResult = Mux(rfResult.sign, -(rfResult.sig.zext), rfResult.sig.zext)
  val fp16Norm = Module(new Normalization(9, signedResult.getWidth, 23))
  fp16Norm.io.exp         := Mux(rfResult.isZero, (-256).S(9.W), rfResult.exp)
  fp16Norm.io.sum         := signedResult
  fp16Norm.io.globalFlags := addCAlignPipe.bits.globalFlags
  fp16Norm.io.isFP16      := true.B

  val finalResult = MuxCase(rawResult, Seq(
    (addCAlignPipe.bits.globalFlags.qNaN && !isFP16Out) -> FP32.qNaN,
    (addCAlignPipe.bits.globalFlags.pINF && !isFP16Out) -> FP32.pINF,
    (addCAlignPipe.bits.globalFlags.nINF && !isFP16Out) -> FP32.nINF,
    isFP16Out -> fp16Norm.io.result,
  ))

  val sOut     = Wire(Decoupled(new MUL_ADD_HPOutput(config)))
  val sOutPipe = sOut.handshakePipeIf(true)

  addCAlignPipe.ready := sOut.ready
  sOut.valid          := addCAlignPipe.valid
  sOut.bits.result    := finalResult

  io.out <> sOutPipe
}

import LeanC.Types
import LeanC.TypeClasses

/-!
# Operators — per-operation types + grouping classes (open extension)

Each operator is a distinct Lean type. Its signature determines the result
index from the operand type. Built-in fixed-width arithmetic, bitwise and shift operators promote 8- and
16-bit integers to signed I32. I32/U32 and I64/U64 retain their type. Comparisons and logical operators produce I32.

An extension can register a new operator and signature. The checked Clight
interface additionally requires a semantic rule for its operands and result.
The remaining draft signatures and proof obligations are inventoried in
`doc/expression_hardening.md`. -/

namespace LeanC

/-! ## Unary operators: one type per op -/

inductive CNegOp where | neg deriving DecidableEq, Repr
inductive CNotOp where | not deriving DecidableEq, Repr
inductive CBnotOp where | bnot deriving DecidableEq, Repr

/-- Typed cases used by the source evaluator, resource rules and lowering. -/
inductive UnaryOperation where
  | neg | not | bnot
  deriving DecidableEq, Repr

class IsCUnOp (Op : Type) where
  operation : Op → UnaryOperation

def unaryOperation {Op : Type} [IsCUnOp Op] (op : Op) := IsCUnOp.operation op

instance : IsCUnOp CNegOp where operation | .neg => .neg
instance : IsCUnOp CNotOp where operation | .not => .not
instance : IsCUnOp CBnotOp where operation | .bnot => .bnot

/-- Group: arithmetic unary (`-x`). -/
class IsArithUnOp (Op : Type) extends IsCUnOp Op where
/-- Group: logical unary (`!x` → int). -/
class IsLogicUnOp (Op : Type) extends IsCUnOp Op where
/-- Group: bitwise unary (`~x`). -/
class IsBitUnOp (Op : Type) extends IsCUnOp Op where

instance : IsArithUnOp CNegOp where operation | .neg => .neg
instance : IsLogicUnOp CNotOp where operation | .not => .not
instance : IsBitUnOp CBnotOp where operation | .bnot => .bnot

/-- The selected Clight target promotes 8- and 16-bit integers to signed I32. -/
abbrev PromotedInteger (sz : CIntSize) (signed : Bool) :=
  match sz with
  | .I8 | .I16 => CInt32Type
  | .I32 => CIntType .I32 signed
  | .I64 => CIntType .I64 signed

/-- Typing rule for unary operators: `Op` maps `In` to `Out`. -/
class UnOpSig (Op In : Type) (Out : outParam Type) where

instance : UnOpSig CNegOp (CFloatType .F32) (CFloatType .F32) where
instance : UnOpSig CNegOp (CFloatType .F64) (CFloatType .F64) where
instance : UnOpSig CNotOp (CFloatType .F32) (CIntType .I32 true) where
instance : UnOpSig CNotOp (CFloatType .F64) (CIntType .I32 true) where
instance (fmt : BinaryFloatFormat) : UnOpSig CNegOp (CFloatType fmt.size) (CFloatType fmt.size) := by
  cases fmt <;> simp only [BinaryFloatFormat.size] <;> infer_instance
instance (fmt : BinaryFloatFormat) : UnOpSig CNotOp (CFloatType fmt.size) (CIntType .I32 true) := by
  cases fmt <;> simp only [BinaryFloatFormat.size] <;> infer_instance
instance : UnOpSig CNegOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : UnOpSig CBnotOp (CIntType sz signed) (PromotedInteger sz signed) where
instance [IsIntegerType α] : UnOpSig CNotOp α (CIntType .I32 true) where
instance [IsPointedCType α] : UnOpSig CNotOp (CPointerType α) CInt32Type where

/-! ## Binary operators: one type per op -/

inductive CAddOp where | add deriving DecidableEq, Repr
inductive CSubOp where | sub deriving DecidableEq, Repr
inductive CMulOp where | mul deriving DecidableEq, Repr
inductive CDivOp where | div deriving DecidableEq, Repr
inductive CModOp where | mod deriving DecidableEq, Repr
inductive CLtOp where | lt deriving DecidableEq, Repr
inductive CLeOp where | le deriving DecidableEq, Repr
inductive CEqOp where | eq deriving DecidableEq, Repr
inductive CGeOp where | ge deriving DecidableEq, Repr
inductive CGtOp where | gt deriving DecidableEq, Repr
inductive CNeOp where | ne deriving DecidableEq, Repr
inductive CAndOp where | and deriving DecidableEq, Repr
inductive COrOp where | or deriving DecidableEq, Repr
inductive CXorOp where | xor deriving DecidableEq, Repr
inductive CShlOp where | shl deriving DecidableEq, Repr
inductive CShrOp where | shr deriving DecidableEq, Repr
inductive CLandOp where | land deriving DecidableEq, Repr
inductive CLorOp where | lor deriving DecidableEq, Repr

/-- Typed cases used by the source evaluator, resource rules and lowering. -/
inductive BinaryOperation where
  | add | sub | mul | div | mod | lt | le | eq | ge | gt | ne | and | or | xor | shl | shr | land | lor
  deriving DecidableEq, Repr

class IsCBinOp (Op : Type) where
  operation : Op → BinaryOperation

def binaryOperation {Op : Type} [IsCBinOp Op] (op : Op) := IsCBinOp.operation op

instance : IsCBinOp CAddOp where operation | .add => .add
instance : IsCBinOp CSubOp where operation | .sub => .sub
instance : IsCBinOp CMulOp where operation | .mul => .mul
instance : IsCBinOp CDivOp where operation | .div => .div
instance : IsCBinOp CModOp where operation | .mod => .mod
instance : IsCBinOp CLtOp where operation | .lt => .lt
instance : IsCBinOp CLeOp where operation | .le => .le
instance : IsCBinOp CEqOp where operation | .eq => .eq
instance : IsCBinOp CGeOp where operation | .ge => .ge
instance : IsCBinOp CGtOp where operation | .gt => .gt
instance : IsCBinOp CNeOp where operation | .ne => .ne
instance : IsCBinOp CAndOp where operation | .and => .and
instance : IsCBinOp COrOp where operation | .or => .or
instance : IsCBinOp CXorOp where operation | .xor => .xor
instance : IsCBinOp CShlOp where operation | .shl => .shl
instance : IsCBinOp CShrOp where operation | .shr => .shr
instance : IsCBinOp CLandOp where operation | .land => .land
instance : IsCBinOp CLorOp where operation | .lor => .lor

/-- Group: arithmetic (`+ - * / %`). -/
class IsArithBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: comparison (`< <= ==`, return signed int). -/
class IsCmpBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: bitwise (`& | ^`, integer promotions). -/
class IsBitwiseBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: shift (`<< >>`, promoted left operand). -/
class IsShiftBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: logic (`&& ||`, return signed int). -/
class IsLogicBinOp (Op : Type) extends IsCBinOp Op where

instance : IsArithBinOp CAddOp where operation | .add => .add
instance : IsArithBinOp CSubOp where operation | .sub => .sub
instance : IsArithBinOp CMulOp where operation | .mul => .mul
instance : IsArithBinOp CDivOp where operation | .div => .div
instance : IsArithBinOp CModOp where operation | .mod => .mod
instance : IsCmpBinOp CLtOp where operation | .lt => .lt
instance : IsCmpBinOp CLeOp where operation | .le => .le
instance : IsCmpBinOp CEqOp where operation | .eq => .eq
instance : IsCmpBinOp CGeOp where operation | .ge => .ge
instance : IsCmpBinOp CGtOp where operation | .gt => .gt
instance : IsCmpBinOp CNeOp where operation | .ne => .ne
instance : IsBitwiseBinOp CAndOp where operation | .and => .and
instance : IsBitwiseBinOp COrOp where operation | .or => .or
instance : IsBitwiseBinOp CXorOp where operation | .xor => .xor
instance : IsShiftBinOp CShlOp where operation | .shl => .shl
instance : IsShiftBinOp CShrOp where operation | .shr => .shr
instance : IsLogicBinOp CLandOp where operation | .land => .land
instance : IsLogicBinOp CLorOp where operation | .lor => .lor

/-- The homogeneous raw operator's result can be inferred from its operands.
Checked mixed addition inserts the required conversions at construction. -/
class BinOpSig (Op In : Type) (Out : outParam Type) where

instance : BinOpSig CAddOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CSubOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CMulOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CDivOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CModOp (CIntType sz signed) (PromotedInteger sz signed) where
instance [IsIntegerType α] : BinOpSig CLtOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CLeOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CEqOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CGeOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CGtOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CNeOp α (CIntType .I32 true) where
instance : BinOpSig CAndOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig COrOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CXorOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CShlOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CShrOp (CIntType sz signed) (PromotedInteger sz signed) where
instance [IsIntegerType α] : BinOpSig CLandOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CLorOp α (CIntType .I32 true) where

/-- Each constructor determines both the source and destination of a permitted cast.
The U8/I32 promotion and narrowing witnesses have Clight semantics in the checked scalar API. -/
inductive ValidCast : (α β : Type) → Type where
| integer {src : CIntSize} {signed : Bool} (dst : CIntSize) (dstSigned : Bool) :
    ValidCast (CIntType src signed) (CIntType dst dstSigned)
| charToInt (dst : CIntSize) (signed : Bool) : ValidCast (CCharType Unit) (CIntType dst signed)
| floatFormat (src dst : BinaryFloatFormat) : ValidCast (CFloatType src.size) (CFloatType dst.size)
| floatToInteger (fmt : BinaryFloatFormat) (sz : CIntSize) (signed : Bool) :
    ValidCast (CFloatType fmt.size) (CIntType sz signed)
| integerToFloat {sz : CIntSize} {signed : Bool} (fmt : BinaryFloatFormat) :
    ValidCast (CIntType sz signed) (CFloatType fmt.size)
| charToFloat (fmt : BinaryFloatFormat) : ValidCast (CCharType Unit) (CFloatType fmt.size)
/-- Explicit scalar lvalue conversions let a volatile access supply the
unqualified value to its consumer. -/
| readInteger (sz : CIntSize) (signed : Bool) :
    ValidCast (CTypeQualificationVolatile (CIntType sz signed)) (CIntType sz signed)
| readChar : ValidCast (CTypeQualificationVolatile (CCharType Unit)) (CCharType Unit)
| readFloat (fmt : BinaryFloatFormat) :
    ValidCast (CTypeQualificationVolatile (CFloatType fmt.size)) (CFloatType fmt.size)
/-- Recovery of an integer object pointer. The cast gives no evidence of
alignment, object lifetime, initialization or permission to dereference. -/
| fromVoid {sz : CIntSize} {signed : Bool} :
    ValidCast (CPointerType CVoidType) (CPointerType (CIntType sz signed))
| promoteU8 : ValidCast CUInt8Type CInt32Type
| narrowU8 : ValidCast CInt32Type CUInt8Type
| widen8_16 : ValidCast (CIntType .I8 true) (CIntType .I16 true)
| widen16_32 : ValidCast (CIntType .I16 true) (CIntType .I32 true)
| widen32_64 : ValidCast (CIntType .I32 true) (CIntType .I64 true)
| toUnsigned32 : ValidCast (CIntType .I32 true) (CIntType .I32 false)
| toFloat32 : ValidCast (CIntType .I32 true) (CFloatType .F32)

end LeanC

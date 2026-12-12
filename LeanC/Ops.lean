import LeanC.Types
import LeanC.TypeClasses
import LeanC.Values

/-!
# Operators — per-operation types + grouping classes (open extension)

Each operator is a distinct Lean type. Its signature determines the result
index from the operand type. Built-in addition promotes 8- and 16-bit
integer operands to signed I32 on the selected target. I32/U32 and I64/U64
addition retain their type. Comparisons and logical operators produce I32.

An extension can register a new operator and signature. The checked Clight
interface additionally requires a semantic rule for its operands and result.
The remaining draft signatures and proof obligations are inventoried in
`doc/expression_hardening.md`. -/

namespace LeanC

/-! ## Unary operators: one type per op -/

inductive CNegOp where | neg deriving DecidableEq, Repr
inductive CNotOp where | not deriving DecidableEq, Repr
inductive CBnotOp where | bnot deriving DecidableEq, Repr

/-- Base class for unary operators (emission). -/
class IsCUnOp (Op : Type) where
  emitUn : Op → String

instance : IsCUnOp CNegOp where emitUn | .neg => "-"
instance : IsCUnOp CNotOp where emitUn | .not => "!"
instance : IsCUnOp CBnotOp where emitUn | .bnot => "~"

/-- Group: arithmetic unary (`-x`). -/
class IsArithUnOp (Op : Type) extends IsCUnOp Op where
/-- Group: logical unary (`!x` → int). -/
class IsLogicUnOp (Op : Type) extends IsCUnOp Op where
/-- Group: bitwise unary (`~x`). -/
class IsBitUnOp (Op : Type) extends IsCUnOp Op where

instance : IsArithUnOp CNegOp where emitUn | .neg => "-"
instance : IsLogicUnOp CNotOp where emitUn | .not => "!"
instance : IsBitUnOp CBnotOp where emitUn | .bnot => "~"

/-- Typing rule for unary operators: `Op` maps `In` to `Out`. -/
class UnOpSig (Op In Out : Type) where

instance : UnOpSig CNegOp (CFloatType .F32) (CFloatType .F32) where
instance : UnOpSig CNegOp (CFloatType .F64) (CFloatType .F64) where
instance : UnOpSig CNotOp (CFloatType .F32) (CIntType .I32 true) where
instance : UnOpSig CNotOp (CFloatType .F64) (CIntType .I32 true) where
instance (fmt : BinaryFloatFormat) : UnOpSig CNegOp (CFloatType fmt.size) (CFloatType fmt.size) := by
  cases fmt <;> simp only [BinaryFloatFormat.size] <;> infer_instance
instance (fmt : BinaryFloatFormat) : UnOpSig CNotOp (CFloatType fmt.size) (CIntType .I32 true) := by
  cases fmt <;> simp only [BinaryFloatFormat.size] <;> infer_instance
instance [IsIntegerType α] : UnOpSig CNegOp α α where
instance [IsIntegerType α] : UnOpSig CBnotOp α α where
instance [IsIntegerType α] : UnOpSig CNotOp α (CIntType .I32 true) where

/-- Emit (generic over `Op`). Keeps old `emitUnOp op` call shape. -/
def emitUnOp {Op : Type} [IsCUnOp Op] (op : Op) : String :=
  IsCUnOp.emitUn op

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

/-- Base class for binary operators (emission). -/
class IsCBinOp (Op : Type) where
  emitBin : Op → String

instance : IsCBinOp CAddOp where emitBin | .add => "+"
instance : IsCBinOp CSubOp where emitBin | .sub => "-"
instance : IsCBinOp CMulOp where emitBin | .mul => "*"
instance : IsCBinOp CDivOp where emitBin | .div => "/"
instance : IsCBinOp CModOp where emitBin | .mod => "%"
instance : IsCBinOp CLtOp where emitBin | .lt => "<"
instance : IsCBinOp CLeOp where emitBin | .le => "<="
instance : IsCBinOp CEqOp where emitBin | .eq => "=="
instance : IsCBinOp CGeOp where emitBin | .ge => ">="
instance : IsCBinOp CGtOp where emitBin | .gt => ">"
instance : IsCBinOp CNeOp where emitBin | .ne => "!="
instance : IsCBinOp CAndOp where emitBin | .and => "&"
instance : IsCBinOp COrOp where emitBin | .or => "|"
instance : IsCBinOp CXorOp where emitBin | .xor => "^"
instance : IsCBinOp CShlOp where emitBin | .shl => "<<"
instance : IsCBinOp CShrOp where emitBin | .shr => ">>"
instance : IsCBinOp CLandOp where emitBin | .land => "&&"
instance : IsCBinOp CLorOp where emitBin | .lor => "||"

/-- Group: arithmetic (`+ - * / %`). -/
class IsArithBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: comparison (`< <= ==`, return signed int). -/
class IsCmpBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: bitwise (`& | ^`, preserve type). -/
class IsBitwiseBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: shift (`<< >>`, preserve type). -/
class IsShiftBinOp (Op : Type) extends IsCBinOp Op where
/-- Group: logic (`&& ||`, return signed int). -/
class IsLogicBinOp (Op : Type) extends IsCBinOp Op where

instance : IsArithBinOp CAddOp where emitBin | .add => "+"
instance : IsArithBinOp CSubOp where emitBin | .sub => "-"
instance : IsArithBinOp CMulOp where emitBin | .mul => "*"
instance : IsArithBinOp CDivOp where emitBin | .div => "/"
instance : IsArithBinOp CModOp where emitBin | .mod => "%"
instance : IsCmpBinOp CLtOp where emitBin | .lt => "<"
instance : IsCmpBinOp CLeOp where emitBin | .le => "<="
instance : IsCmpBinOp CEqOp where emitBin | .eq => "=="
instance : IsCmpBinOp CGeOp where emitBin | .ge => ">="
instance : IsCmpBinOp CGtOp where emitBin | .gt => ">"
instance : IsCmpBinOp CNeOp where emitBin | .ne => "!="
instance : IsBitwiseBinOp CAndOp where emitBin | .and => "&"
instance : IsBitwiseBinOp COrOp where emitBin | .or => "|"
instance : IsBitwiseBinOp CXorOp where emitBin | .xor => "^"
instance : IsShiftBinOp CShlOp where emitBin | .shl => "<<"
instance : IsShiftBinOp CShrOp where emitBin | .shr => ">>"
instance : IsLogicBinOp CLandOp where emitBin | .land => "&&"
instance : IsLogicBinOp CLorOp where emitBin | .lor => "||"

/-- The homogeneous raw operator's result can be inferred from its operands.
Checked mixed addition inserts the required conversions at construction. -/
class BinOpSig (Op In : Type) (Out : outParam Type) where

/-- CompCert's 32-bit int represents all values of narrower integer operands. -/
instance {signed} : BinOpSig CAddOp (CIntType .I8 signed) CInt32Type where
instance {signed} : BinOpSig CAddOp (CIntType .I16 signed) CInt32Type where
instance {signed} : BinOpSig CAddOp (CIntType .I32 signed) (CIntType .I32 signed) where
instance {signed} : BinOpSig CAddOp (CIntType .I64 signed) (CIntType .I64 signed) where
instance [IsIntegerType α] : BinOpSig CSubOp α α where
instance [IsIntegerType α] : BinOpSig CMulOp α α where
instance [IsIntegerType α] : BinOpSig CDivOp α α where
instance [IsIntegerType α] : BinOpSig CModOp α α where
instance [IsIntegerType α] : BinOpSig CLtOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CLeOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CEqOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CGeOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CGtOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CNeOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CAndOp α α where
instance [IsIntegerType α] : BinOpSig COrOp α α where
instance [IsIntegerType α] : BinOpSig CXorOp α α where
/-- A shift inherits the promoted left operand's type. Its count can be
represented at a different width. -/
abbrev PromotedInteger (sz : CIntSize) (signed : Bool) :=
  match sz with
  | .I8 | .I16 => CInt32Type
  | .I32 => CIntType .I32 signed
  | .I64 => CIntType .I64 signed

instance : BinOpSig CShlOp (CIntType sz signed) (PromotedInteger sz signed) where
instance : BinOpSig CShrOp (CIntType sz signed) (PromotedInteger sz signed) where
instance [IsIntegerType α] : BinOpSig CLandOp α (CIntType .I32 true) where
instance [IsIntegerType α] : BinOpSig CLorOp α (CIntType .I32 true) where

/-- Emit (generic over `Op`). Keeps old `emitBinOp op` call shape. -/
def emitBinOp {Op : Type} [IsCBinOp Op] (op : Op) : String :=
  IsCBinOp.emitBin op

end LeanC

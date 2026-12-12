import LeanC.Types
import LeanC.TypeClasses
import LeanC.Arrays
import LeanC.Context
import LeanC.Literals
import LeanC.Variables
import LeanC.Ops

/-!
# Expression syntax

`CExpr Γ α` records a result type and construction evidence. The built-in
operator instances describe the draft DSL rules. Agreement with C integer
promotions, defined evaluation and emission belongs to the expression
verification milestone in `doc/expression_hardening.md`.

The static index constructor checks a bound at a constant index. The
computed form retains its integer operand. Its certified use requires
bounds on that operand for every input in the declared domain. The
variable constructor requires the declared type at its actual binding index.
A field projection requires the selected slot in the aggregate schema to have its result type.
Expression result types live in `Type 0`.

Every call uses the same positional declaration evidence as an object.
`CExpr.invoke` retains the prototype and typed argument trees.
Argument charges are derived from these trees. Only the printer spells identifiers.
-/

namespace LeanC
universe v

/-- Type-0 constant index for `within_bounds` proofs (see module doc).
`CConstIndex` cannot be used here (universe `Type (u+1)` vs `Type 0`). -/
inductive CNatIndex (v : Nat) : Type where
| mk
instance {v : Nat} : CIndex (CNatIndex v) where
  isIndex := True
  value := v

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
| promoteU8 : ValidCast CUInt8Type CInt32Type
| narrowU8 : ValidCast CInt32Type CUInt8Type
| widen8_16 : ValidCast (CIntType .I8 true) (CIntType .I16 true)
| widen16_32 : ValidCast (CIntType .I16 true) (CIntType .I32 true)
| widen32_64 : ValidCast (CIntType .I32 true) (CIntType .I64 true)
| toUnsigned32 : ValidCast (CIntType .I32 true) (CIntType .I32 false)
| toFloat32 : ValidCast (CIntType .I32 true) (CFloatType .F32)

/-- Field lookup in the aggregate declaration used by an expression. -/
class CFieldTypes (S : Type) where
  fieldType : Nat → Option Type

instance (fields : List Type) (tag : Option Nat) : CFieldTypes (CStructType fields tag) where
  fieldType i := fields[i]?
instance (fields : List Type) (tag : Option Nat) : CFieldTypes (CUnionType fields tag) where
  fieldType i := fields[i]?

class HasStructField (S : Type) (idx : Nat) (α : Type) [CFieldTypes S] : Prop where
  declared : CFieldTypes.fieldType S idx = some α

/-- A field access keeps the declaration used for lookup. A named bit-field
has the integer result type that CompCert derives from its width and carrier. -/
class inductive CFieldResult : Type → Type → Prop where
  | ordinary (α : Type) [IsCType α] : CFieldResult α α
  | bitfield {α : Type} (c : CBitfieldCarrier α) (n : Nat) (valid : c.widthOK n false = true) :
      CFieldResult (@CBitfield α c n false valid) (c.resultType n false)

attribute [instance] CFieldResult.ordinary

/-- Expression syntax indexed by its draft C result type. The equality
witnesses guide dependent elimination. The other premises use
`litFitsType`, operator signatures, `ValidCast`, scope, array and field
instances. Their definitions determine the strength of each check. -/
inductive CExpr (Γ : Type v) [CContext Γ] : (α : Type) → [IsCType α] → Type 1 where
| lit   {α : Type} [IsCType α] : (l : CLiteral α) → litFitsType l = true → CExpr Γ α
| var   {α : Type} [IsCType α] : CVarRef Γ α → CExpr Γ α
| unop  {Op In Out : Type} [IsCType In] [IsCType Out] [IsCUnOp Op] [UnOpSig Op In Out] :
    Op → CExpr Γ In → CExpr Γ Out
| binop {Op In Out : Type} [IsCType In] [IsCType Out] [IsCBinOp Op] [BinOpSig Op In Out] :
    Op → CExpr Γ In → CExpr Γ In → CExpr Γ Out
| shift {Op In Count Out : Type} [IsCType In] [IsCType Count] [IsCType Out]
    [IsIntegerType In] [IsIntegerType Count] [IsShiftBinOp Op] [BinOpSig Op In Out] :
    Op → CExpr Γ In → CExpr Γ Count → CExpr Γ Out
| cast  {α β : Type} [IsCType α] [IsCType β] :
    CExpr Γ α → ValidCast α β → CExpr Γ β
/-- Pointer addition counts elements. The certified path checks the live
extent at each addition, including intermediate one-past positions. -/
| ptrAdd {β γ : Type} {sz : CIntSize} {signed : Bool}
    [IsCType β] [IsPointedCType β] [IsCType γ] :
    CExpr Γ (CPointerType β) → CExpr Γ (CIntType sz signed) → γ = CPointerType β → CExpr Γ γ
/-- A dereference is typed by its pointer operand. Its safety depends
on the individual pointer and the current memory at evaluation. -/
| deref {β : Type} [IsCType β] [IsPointedCType β] :
    CExpr Γ (CPointerType β) → CExpr Γ β
| addr  {α β : Type} [IsCType α] [IsCType β] :
    CVarRef Γ α → β = CPointerType α → CExpr Γ β
| index {γ β : Type} {n : Nat} [IsCType γ] [IsCType β] [IsPointedCType β] :
    CExpr Γ γ → γ = CGlobalStaticMemoryBlock β n → Fin n → CExpr Γ β
| indexAt {γ β : Type} {n : Nat} {sz : CIntSize} {signed : Bool}
    [IsCType γ] [IsCType β] [IsPointedCType β] :
    CExpr Γ γ → γ = CGlobalStaticMemoryBlock β n → CExpr Γ (CIntType sz signed) → CExpr Γ β
| field {S α : Type} [IsCType S] [IsCType α] [CFieldTypes S] :
    CExpr Γ S → (idx : Nat) → (member : Type := α) → [HasStructField S idx member] →
    [CFieldResult member α] → CExpr Γ α
| tern  {α : Type} [IsCType α] {sz : CIntSize} {signed : Bool} :
    CExpr Γ (CIntType sz signed) → CExpr Γ α → CExpr Γ α → CExpr Γ α
/-- A nonvariadic prototype fixes the number and types of arguments.
Keep the embedded trees, including calls inside other calls. Only the
callee contract is stored. LeanC computes argument costs recursively. -/
| invoke {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts} :
    (callee : CVarRef Γ (CFunctionType params false α)) →
    ((i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i)) →
    (declaredTime declaredMem : Nat → Nat) → CExpr Γ α

/-- Project an ordinary field using the member list of the original declaration. -/
def CStructType.field {ts : List Type} {tag : Option Nat} (_ : CStructType ts tag) {Γ : Type v} [CContext Γ]
    (base : CExpr Γ (CStructType ts tag)) (i : Nat) {α : Type} [IsCType α]
    (member : ts[i]? = some α := by rfl) : CExpr Γ α :=
  letI : HasStructField (CStructType ts tag) i α := ⟨member⟩
  .field base i

def CUnionType.field {ts : List Type} {tag : Option Nat} (_ : CUnionType ts tag) {Γ : Type v} [CContext Γ]
    (base : CExpr Γ (CUnionType ts tag)) (i : Nat) {α : Type} [IsCType α]
    (member : ts[i]? = some α := by rfl) : CExpr Γ α :=
  letI : HasStructField (CUnionType ts tag) i α := ⟨member⟩
  .field base i

/-- Project a named bit-field from a source aggregate using its original declaration. -/
def CExpr.bitfield {Γ : Type v} [CContext Γ] {S : Type} [IsCType S] [CFieldTypes S]
    (base : CExpr Γ S) (i : Nat) {α : Type} [c : CBitfieldCarrier α] {n : Nat}
    {valid : c.widthOK n false = true}
    (member : CFieldTypes.fieldType S i = some (CBitfield α n false valid)) :
    CExpr Γ (c.resultType n false) :=
  letI : HasStructField S i (CBitfield α n false valid) := ⟨member⟩
  letI := CFieldResult.bitfield c n valid
  .field base i (CBitfield α n false valid)

/-- Same-type addition requires a signature whose result really is the input type. -/
theorem add_preserves_type {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [BinOpSig CAddOp α α] (l r : CExpr Γ α) :
    ∃ (e : CExpr Γ α), e = CExpr.binop (Op := CAddOp) .add l r :=
  ⟨_, rfl⟩

example {Γ : Type v} [CContext Γ] (l r : CExpr Γ CUInt8Type) : CExpr Γ CInt32Type :=
  CExpr.binop CAddOp.add l r

example {Γ : Type v} [CContext Γ]
    (l r : CExpr Γ CUInt32Type) :
    CExpr Γ CUInt32Type :=
  CExpr.binop (Op := CAddOp) .add l r

example {Γ : Type v} [CContext Γ]
    (_ : CExpr Γ CUInt32Type) :
    IsIntegerNonnegative CUInt32Type :=
  inferInstance

/-- `lt` returns signed `I32`, never the operand type. -/
example {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [IsIntegerType α]
    (l r : CExpr Γ α) :
    CExpr Γ (CIntType .I32 true) :=
  CExpr.binop (Op := CLtOp) .lt l r

/-- `&&` returns signed `I32` as well. -/
example {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [IsIntegerType α]
    (l r : CExpr Γ α) :
    CExpr Γ (CIntType .I32 true) :=
  CExpr.binop (Op := CLandOp) .land l r

/-- `!x` returns signed `I32`. -/
example {Γ : Type v} [CContext Γ]
    {α : Type} [IsCType α] [IsIntegerType α]
    (e : CExpr Γ α) :
    CExpr Γ (CIntType .I32 true) :=
  CExpr.unop (Op := CNotOp) .not e

/-- Unary minus promotes a byte before negation. -/
example {Γ : Type v} [CContext Γ] (e : CExpr Γ CUInt8Type) : CExpr Γ CInt32Type :=
  CExpr.unop (Op := CNegOp) .neg e

end LeanC

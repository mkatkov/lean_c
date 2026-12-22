import LeanC.TypeClasses
import LeanC.Scopes

/-!
# C Type System for lean_c

This module defines the core C type system including:
- Basic types (integers, floats, void)
- Composite types (pointers, structs, unions, functions)
- Type size and alignment calculations
- Type resolution and code generation framework

It provides a foundation for representing and manipulating C types within the LeanC framework.
The implementation has the following structure:
for each actual C Type there is a corresponding Lean inductive type definition.
filtering arguments is performed using type classes withthe following convention:
class IsC<Question> (α : Type u) where
  isC<Question> : Prop

This has two main advantages:
1. It allows us to define generic functions that can operate on any C type by constraining
   the type parameters using these type classes.
2. It provides a clear and extensible way to categorize and manage different C types
3. having Prop for the result allows to prove correctness if one need to do so.


types:
void
char types
integer types
floating point types
pointer types
array types
struct types
union types
function types
typedef types


- there are some minor issues with type qualifications that need to be resolved. in particular in functions.
-/

namespace LeanC
universe u

class CProgramContext where
  is_context := True

instance : CTypeSize CIntSize where
  size_of
    | CIntSize.I8 => 1
    | CIntSize.I16 => 2
    | CIntSize.I32 => 4
    | CIntSize.I64 => 8

inductive CFloatSize where
  | F16
  | F32
  | F64

/-- Floating formats represented directly by CompCert Clight. -/
inductive BinaryFloatFormat where
  | binary32 | binary64
  deriving DecidableEq

def BinaryFloatFormat.size : BinaryFloatFormat → CFloatSize
  | .binary32 => .F32 | .binary64 => .F64

def BinaryFloatFormat.width : BinaryFloatFormat → Nat
  | .binary32 => 32 | .binary64 => 64

instance : CTypeSize CFloatSize where
  size_of
    | CFloatSize.F16 => 2
    | CFloatSize.F32 => 4
    | CFloatSize.F64 => 8


/-- Applying const to a pointee only produces an object type when the
underlying type was an object. Qualified void has its own pointer rule. -/
inductive CTypeQualificationConst (α : Type u) [IsPointedCType α] where
  | mk
instance  (α : Type u) [IsCType α] :  IsCType (CTypeQualificationConst α) where
  isCType := True

inductive CTypeQualificationVolatile (α : Type u) [IsCType α] where
  | mk
instance  (α : Type u) [IsCType α] :  IsCType (CTypeQualificationVolatile α) where
  isCType := True

inductive CTypeQualificationRestrict (α : Type u) [IsCType α] where
  | mk
instance  (α : Type u) [IsCType α] :  IsCType (CTypeQualificationRestrict α) where
  isCType := True

/-- Void type
it is not a CType, only ref to void is a c type that we will deal in pointer section.

-/
inductive CVoidType  where
  | mk : CVoidType
/-- in addition to any c type we can have a pointer to void. -/
instance : IsPointedCType CVoidType where
  isPointedCType := True

/-- A pointer to const void can occur in a prototype. Neither void nor
const void supplies the object evidence required for a dereference. -/
instance : IsPointedCType (CTypeQualificationConst CVoidType) where
  isPointedCType := True

/-- Void type (α - type qualification) -/
inductive CCharType (α : Type) where
  | mk : CCharType α
instance {α :Type} : CTypeSize (CCharType α) where
  size_of _ := 1
instance {α : Type} : IsCType (CCharType α) where
  isCType := True

/-- CTypedef represents a C typedef definition. -/
inductive CTypedef (α:Type u) [IsCType α]   where
  | mk : CTypedef α


instance (sz : CIntSize) (sgn : Bool) :  IsCType (CIntType sz sgn) where
  isCType := True
  integer := some ⟨(sz,sgn),rfl⟩
instance (sz : CIntSize) (sgn : Bool) : CTypeSize (CIntType sz sgn) where
  size_of (_x: CIntType sz sgn ):= CTypeSize.size_of sz
instance {sz:CIntSize} {sgn:Bool} : IsIntegerType (CIntType sz sgn) where
 isIntegerType := True

example := CIntType CIntSize.I8 false

abbrev CUInt8Type := CIntType CIntSize.I8 false
abbrev CUInt16Type := CIntType CIntSize.I16 false
abbrev CUInt32Type := CIntType CIntSize.I32 false
abbrev CUInt64Type := CIntType CIntSize.I64 false
abbrev CInt8Type := CIntType CIntSize.I8 true
abbrev CInt16Type := CIntType CIntSize.I16 true
abbrev CInt32Type := CIntType CIntSize.I32 true
abbrev CInt64Type := CIntType CIntSize.I64 true

example := IsIntegerType.isIntegerType CInt64Type

inductive CFloatType (sz : CFloatSize) where
| mk : CFloatType sz
instance (sz : CFloatSize) : IsCType (CFloatType sz) where
  isCType := True

/-- CPointer_t represents a C pointer type.
There is no restriction to what pointer type can point to.
-/
inductive CPointerType (α : Type u) [IsPointedCType α] where
  | mk : CPointerType α
instance (α : Type u) [IsPointedCType α] : IsCType (CPointerType α) where
  isCType := True

/-- A bit-field's storage type is the existing integer type, possibly volatile. -/
class CBitfieldCarrier (α : Type) where
  size : CIntSize
  signed : Bool
  volatile : Bool
  represents : (if volatile then CTypeQualificationVolatile (CIntType size signed)
    else CIntType size signed) = α

instance (sz : CIntSize) (sg : Bool) : CBitfieldCarrier (CIntType sz sg) :=
  ⟨sz, sg, false, rfl⟩
instance (sz : CIntSize) (sg : Bool) : CBitfieldCarrier (CTypeQualificationVolatile (CIntType sz sg)) :=
  ⟨sz, sg, true, rfl⟩

def CBitfieldCarrier.widthOK (c : CBitfieldCarrier α) (n : Nat) (padding : Bool) : Bool :=
  let fits := match c.size with
    | .I8 => decide (n ≤ 8) | .I16 => decide (n ≤ 16) | .I32 => decide (n ≤ 32) | .I64 => false
  fits && (padding || decide (0 < n))

/-- A zero-width field denotes padding. Clight supports 8-, 16- and 32-bit carriers. -/
inductive CBitfield (α : Type) [c : CBitfieldCarrier α] (n : Nat) (padding : Bool := false)
    (valid : c.widthOK n padding = true := by decide) where
  | mk

instance {α : Type} [c : CBitfieldCarrier α] (n padding) (valid : c.widthOK n padding = true) :
    IsStructType (CBitfield α n padding valid) where
  isStructType := True

/-- CompCert reads a narrower unsigned bit-field as signed at its carrier size. -/
def CBitfieldCarrier.resultType (c : CBitfieldCarrier α) (n : Nat) (parentVolatile : Bool) : Type :=
  let sg := c.signed || decide (n < 8 * CTypeSize.size_of c.size)
  if c.volatile || parentVolatile then CTypeQualificationVolatile (CIntType c.size sg) else CIntType c.size sg

instance (c : CBitfieldCarrier α) (n : Nat) (v : Bool) : IsCType (c.resultType n v) := by
  unfold CBitfieldCarrier.resultType
  split <;> infer_instance

structure CStructType (τs : List (Type u)) (tag : Option Nat := none) : Type where
  private ofMembers ::
  members : CMemberWitnesses IsStructType τs

@[match_pattern] def CStructType.nil : CStructType ([] : List (Type u)) := ⟨PUnit.unit⟩
@[match_pattern] def CStructType.cons {τs : List (Type u)} (τ : Type u) [h : IsStructType τ] (tail : CStructType τs) :
    CStructType (τ :: τs) := ⟨h, tail.members⟩

@[elab_as_elim, induction_eliminator]
def CStructType.inductionOnMembers {motive : {ts : List (Type u)} → CStructType ts → Sort v}
    (nil : motive .nil)
    (cons : ∀ {ts : List (Type u)} (t : Type u) [IsStructType t] (rest : CStructType ts),
      motive rest → motive (.cons t rest)) {ts : List (Type u)} (decl : CStructType ts) : motive decl :=
  match ts, decl with
  | [], ⟨.unit⟩ => nil
  | t :: ts, ⟨⟨w, tail⟩⟩ => @cons ts t w ⟨tail⟩ (CStructType.inductionOnMembers nil cons ⟨tail⟩)

def CStructType.named {τs : List (Type u)} (d : CStructType τs old) (tag : Nat) : CStructType τs (some tag) :=
  ⟨d.members⟩

instance {α : List (Type u)} {tag : Option Nat} : IsCType (CStructType α tag) where
  isCType := True

example :CStructType [CUInt32Type] := CStructType.cons CUInt32Type CStructType.nil
/- next  example should fail -> we cannot syntesythe IsCType for void type -/
-- example :CStructType [CVoidType, CUInt32Type] := CStructType.cons CVoidType (CStructType.cons CUInt32Type CStructType.nil )

/-- CUnion is similat to CStruct Type-/
inductive CUnionType (α : List (Type u)) (tag : Option Nat := none) where
  | mk : CVarScope α → CUnionType α tag
  /-- Structs and unions share member eligibility, including bit-fields and padding. -/
  | ofFields : CStructType α → CUnionType α tag

def CUnionType.named {τs : List (Type u)} (d : CUnionType τs old) (tag : Nat) : CUnionType τs (some tag) :=
  match d with | .mk fields => .mk fields | .ofFields fields => .ofFields fields

instance {α : List (Type u)} {tag : Option Nat} : IsCType (CUnionType α tag) where
  isCType := True

/-- CFunction represents a C function type.

arguments → (does it have variable arguments? : Bool) → return type
-/

inductive CFunctionType (arg_types : CVarScope γ) (elipses : Bool) (ret_type : Type u) [IsCFuncReturnType ret_type] where
  | mk : CFunctionType arg_types elipses ret_type
instance (arg_types : CVarScope γ) (elipses : Bool) (ret_type : Type u) [IsCFuncReturnType ret_type] :
    IsPointedCType (CFunctionType arg_types elipses ret_type) where
  isPointedCType := True

example := CVarScope.nil
example := CVarScope ([] : List Type)
example : CVarScope [CFloatType CFloatSize.F64] := CVarScope.cons (CFloatType .F64) CVarScope.nil
example : CVarScope [CTypeQualificationVolatile CInt32Type, CFloatType CFloatSize.F64] := CVarScope.cons
  (CTypeQualificationVolatile CInt32Type) (CVarScope.cons
    (CFloatType .F64) CVarScope.nil )
example : CFunctionType
  (CVarScope.cons (CTypeQualificationVolatile CInt32Type) (CVarScope.cons
    (CFloatType .F64) CVarScope.nil  ) ) false (CVoidType ) :=
  CFunctionType.mk

example :=
  let args := CVarScope.cons CInt32Type
              (CVarScope.cons (CFloatType .F64)
              CVarScope.nil )
  let ret := CVoidType
  (CFunctionType.mk : CFunctionType args false ret )
example := CVarScope [CInt32Type, CFloatType .F64]

end LeanC

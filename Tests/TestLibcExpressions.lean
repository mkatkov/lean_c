import LeanC.Native.ByteProbe
import LeanC.Native.BoundedScan

/-!
Can the expressions of the delivered scan be printed by composing
rules for Clight nodes? The existing closed reader handles just signed
arithmetic. This experiment establishes successful rendering for the
read-only scan expressions. It does not certify parsing or C execution.

The caller must supply valid disjoint C bindings for local and temporary
identifiers and evidence for a read-only byte view. Clight erases the
const qualifier. The cast spelling assumes C11 with eight-bit bytes,
32-bit int and size_t equal to 64-bit unsigned long.
-/
namespace Tests.LibcExpressions

open LeanC.Native LeanC.Native.Heap LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ intOfZ_zOfInt)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private def castType (ty : Ctypes.type) : Option String :=
  if ty = intType .s32 then some "int"
  else if ty = intType .u8 then some "unsigned char"
  else if ty = intType .u64 then some "size_t"
  else if ty = ptrType Copy.byte then some "const unsigned char *"
  else if ty = voidPtr then some "void *"
  else none

private def operator (op : Cop.binary_operation) (ty : Ctypes.type) : Option String :=
  match op with
  | .Oadd => if ty = intType .u64 ∨ ty = ptrType Copy.byte then some "+" else none
  | .Olt => if ty = intType .s32 then some "<" else none
  | .Osub => if ty = intType .s32 then some "-" else none
  | .Oeq => if ty = intType .s32 then some "==" else none
  | _ => none

def castText (ty arg : String) := "((" ++ ty ++ ")" ++ arg ++ ")"
def binaryText (op a b : String) := "(" ++ a ++ " " ++ op ++ " " ++ b ++ ")"

/-- Traverse the actual operands, including all explicit promotions.
The Clight annotation determines which operator and cast rules apply.
A missing binding or unsupported node propagates failure. -/
def render (localName temp : ident → Option String) : expr → Option String
  | .Evar id _ => localName id
  | .Etempvar id _ => temp id
  | .Econst_long word ty => do
    guard (ty = intType .u64)
    return (intOfZ (Integers.Int64.unsigned word)).repr ++ "UL"
  | .Ederef p ty => do
    guard (ty = intType .u8)
    return "(*" ++ (← render localName temp p) ++ ")"
  | .Ecast a ty => do
    return castText (← castType ty) (← render localName temp a)
  | .Ebinop op a b ty => do
    return binaryText (← operator op ty) (← render localName temp a) (← render localName temp b)
  | _ => none

variable {localName temp : ident → Option String} {slot : ident}
    {base cursor needle extent : expr} {s i c n : String}

theorem render_literal {x : Int} (fits : InRange .u64 x) :
    render localName temp (integerLiteral .u64 x) = some (x.repr ++ "UL") := by
  simp [integerLiteral,render,guard,unsigned_long fits,intOfZ_zOfInt]

theorem render_guard (idx : temp slot = some i)
    (len : render localName temp extent = some n) :
    render localName temp (Scan.guard slot extent) = some (binaryText "<" i n) := by
  simp [Scan.guard,Copy.counter,render,operator,idx,len]

theorem render_advance (idx : temp slot = some i) :
    ∃ a, Scan.advance slot = .Sset slot a ∧
      render localName temp a = some (binaryText "+" i "1UL") := by
  refine ⟨_,rfl,?_⟩
  rw [render,render_literal (by decide),Copy.counter,render,idx]
  rfl

theorem render_null :
    render localName temp Scan.nullPtr = some "((void *)0UL)" := rfl

def addressText (s i : String) :=
  binaryText "+" (castText "const unsigned char *" s) (castText "size_t" i)

theorem render_address (ptr : render localName temp base = some s)
    (idx : render localName temp cursor = some i) :
    render localName temp (Scan.byteAddress base cursor) = some (addressText s i) := by
  unfold Scan.byteAddress addCode intCastCode
  rw [render,render,render,ptr,idx]
  rfl

theorem render_hit (ptr : render localName temp base = some s)
    (idx : render localName temp cursor = some i) :
    render localName temp (Scan.hit base cursor) = some (castText "void *" (addressText s i)) := by
  rw [Scan.hit,render,render_address ptr idx]
  rfl

theorem render_probe (ptr : render localName temp base = some s)
    (idx : render localName temp cursor = some i)
    (arg : render localName temp needle = some c) :
    render localName temp (Scan.probe base cursor needle) =
      some (binaryText "==" (castText "int" ("(*" ++ addressText s i ++ ")"))
        (castText "int" (castText "unsigned char" c))) := by
  unfold Scan.probe Scan.compareBytes intCastCode Pointer.loadCode indirectPlace
  rw [render,render,render,render,render,render_address ptr idx,arg]
  rfl

-- Signed long and unsupported operations cannot be spelt as unsigned
-- long or fall through to an arbitrary alternative operation.
example : render localName temp (integerLiteral .s64 1) = none := rfl
example (a b : expr) :
    render localName temp (.Ebinop .Osub a b (intType .u64)) = none := rfl

end Tests.LibcExpressions

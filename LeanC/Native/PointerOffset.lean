import LeanC.PointerConstruction
import LeanC.Native.CertifiedPointer

namespace LeanC.Native.Heap
open LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open LeanC.Clight.FloatModel
open CompCert4Lean.Common.AST (memory_chunk)
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

def ptrType (d : ScalarDecl) : Ctypes.type := .Tpointer (scalarExprType d) noattr
def addCode (d : ScalarDecl) (p i : expr) : expr :=
  .Ebinop .Oadd p (.Ecast i (intType .u64)) (ptrType d)

def ptrValue (d : ScalarDecl) (b : block) (i : Nat) := val.Vptr b (sizeWord (offset d i))

variable {d : ScalarDecl} {i j : Nat} {x : Int} {b : block}
    {ge : genv} {e : env} {le : temp_env} {m : mem}

/-- The target scales the offset by the actual pointee size. Negative
displacements use modular target arithmetic. The equation for the final
element is over mathematical integers, before any reduction. -/
theorem shift_value (d : ScalarDecl) (ce : composite_env) (m : mem) (b : block)
    (step : (i : Int) + x = (j : Int)) :
    Cop.sem_binary_operation ce .Oadd (ptrValue d b i) (ptrType d)
      (intValue .u64 x) (intType .u64) m = some (ptrValue d b j) := by
  change some (val.Vptr b (Ptrofs.add (sizeWord (offset d i))
    (Ptrofs.mul (Ptrofs.repr (sizeof ce (scalarExprType d))) (Ptrofs.of_int64 (longWord x))))) = _
  have bytes : sizeof ce (scalarExprType d) = zOfInt (stride d) := by
    rw [← (layout_exact ce d).1, zOfInt_intOfZ]
  have cast : Ptrofs.of_int64 (longWord x) = longWord x := Int64.repr_unsigned_proof _
  rw [bytes, cast]
  change some (val.Vptr b (CompCert4Lean.Lib.Integers.Int64.add (longWord (offset d i))
    (CompCert4Lean.Lib.Integers.Int64.mul (longWord (stride d)) (longWord x)))) = some (.Vptr b (longWord (offset d j)))
  rw [long_mul, long_add, offset, offset, Int.natCast_mul, Int.natCast_mul,
    ← step, Int.add_mul, Int.mul_comm x]

theorem shift_exact {p index : expr} {kind : IntKind}
    (base : ExactValue ge e le m p (ptrValue d b i)) (pointerType : typeof p = ptrType d)
    (arg : ExactValue ge e le m index (intValue kind x)) (ty : typeof index = intType kind)
    (fits : InRange kind x) (step : (i : Int) + x = (j : Int)) :
    ExactValue ge e le m (addCode d p index) (ptrValue d b j) := by
  have cast := int_cast kind .u64 fits m
  rw [← ty, value_convert (k := .u64) rfl] at cast
  refine binary_exact _ base (cast_exact (intType .u64) arg cast) ?_
  rw [pointerType]
  exact shift_value _ _ _ _ step

variable {Γ : Type u} [CContext Γ]

namespace Pointer

variable {a : CExpr Γ (CPointerType d.type)} {path : Pointer d a}
    {bindings : IntegerBindings} {count start pos tests : Nat}

def emit : {a : CExpr Γ (CPointerType d.type)} → Pointer d a → (expr → statement) → statement
  | _, .var r, use => use (pointer r)
  | _, .add base delta, use => base.emit (fun p => delta.emit (fun v => use (addCode d p v)))

def testsBound : {a : CExpr Γ (CPointerType d.type)} → Pointer d a → Nat
  | _, .var _ => 0
  | _, .add base delta => base.testsBound + maxTests delta

theorem EvalIn.bounds (ev : EvalIn bindings count start path pos tests) :
    start ≤ count ∧ pos ≤ count ∧ tests ≤ path.testsBound := by
  induction ev with
  | var h => exact ⟨h,h,Nat.le_refl _⟩
  | add _ right _ inside ih =>
    exact ⟨ih.1,inside,Nat.add_le_add ih.2.2 (maxTests_sound right)⟩

theorem selected (ev : EvalIn bindings count start path pos tests)
    (ints : IntegerMatches bindings le)
    (base : PTree.get (tempId path.root.toNat) le = some (ptrValue d b start))
    (use : expr → statement) (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont)
    (e : env) (m : mem) :
    ∃ p, typeof p = ptrType d ∧ ExactValue ge e le m p (ptrValue d b pos) ∧
      Silent xi ge tests (.State fn (path.emit use) k e le m) (.State fn (use p) k e le m) := by
  induction ev generalizing use with
  | var ok => exact ⟨_, rfl, temp_exact _ base, .done _⟩
  | @add _ _ _ _ prev delta _ _ _ _ _ _ right shift _ ih =>
    obtain ⟨p, pty, ptr, first⟩ := ih base (fun p => delta.emit (fun v => use (addCode d p v)))
    obtain ⟨v, ty, arg, second⟩ := Control.selected right ints
      (fun v => use (addCode d p v)) xi ge fn k e m
    exact ⟨_, rfl, shift_exact ptr pty arg ty right.range shift, Control.join first second⟩

end Pointer
end LeanC.Native.Heap

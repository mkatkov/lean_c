import LeanC.FloatControl
import LeanC.IntegerCall

/-!
The source constructions below use only LeanC. The namespaces are kept
for clients that import these examples with their target proofs.
-/
namespace Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native

abbrev Scope := ScopedDraft [CUInt64Type]
abbrev Input := {x : Int // InRange .u64 x}
def bindings (n : Input) : IntegerBindings := fun i =>
  if i = 0 then some (.u64, n.val) else none

def input : CheckedInteger Scope bindings (.fixed .u64) Subtype.val :=
  .temp _ ⟨0, rfl⟩ (fun _ => rfl) (fun x => x.property)

instance : Nonempty Input := ⟨⟨0,by decide⟩⟩

/-- n ? n : (int64_t)-1. The common type is U64, even on the zero path. -/
def fallback : CheckedInteger Scope bindings (.fixed .s64) (fun _ => -1) := .literal _ _
abbrev selection := (Control.Computes.integer input).select
  ((Control.Computes.integer input).atInputs (fun i : {i : Input // i.val ≠ 0} => i.val))
  ((Control.Computes.integer fallback).atInputs (fun i : {i : Input // i.val = 0} => i.val))
def selectWide := selection.control
def result (n : Input) : Int := if n.val = 0 then 18446744073709551615 else n.val

theorem selected : Control.Computes selectWide bindings result (fun _ => 1) := by
  intro n
  have h := selection n
  unfold result
  by_cases zero : n.val = 0
  · simp only [dite_eq_left zero,ite_eq_left zero] at h ⊢
    exact h
  · simp only [dite_eq_right zero,ite_eq_right zero] at h ⊢
    rw [← convert_preserves n.property]
    exact h

theorem prepared : Control.Prepared
    (((ScopedDraft.empty [CUInt64Type]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) selectWide bindings result :=
  selected.prepareConstant

end Examples.NativeControl.Wide

namespace Examples.NativeScalar
open Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.FloatModel

/-- All U64 inputs, including the maximum value. -/
def parity : CheckedInteger Scope bindings (.fixed .u64) (fun x => x.val % 2) := by
  let a := CheckedInteger.division .remainder input (.literal .u64 2)
    (fun _ => ⟨by decide, fun _ => by decide⟩)
  refine ⟨a.term, fun n => ?_⟩
  have h := a.evaluates n
  change a.term.Evaluates _ ((convertInt .u64 n.val).tmod 2) at h
  rw [convert_preserves n.property, Int.tmod_eq_emod_of_nonneg (show 0 ≤ n.val from n.property.1)] at h
  exact h

private def one : CheckedFloat Scope bindings .binary64 (fun _ => .bitPattern 0x3ff0000000000000) :=
  (FloatLiteral.mk (fmt := .binary64) 0x3ff0000000000000).checked

private def two : CheckedFloat Scope bindings .binary32 (fun _ => .bitPattern 0x40000000) :=
  (FloatLiteral.mk (fmt := .binary32) 0x40000000).checked

/-- ((float)(n % 2) + 1.0) / 2.0f, with both operations at binary64. -/
def mixed := (CheckedScalarExpr.floatArithmetic .sumOp (parity.scalar.toFloat .binary32)
  one.scalar).floatDivide two.scalar

def expected (n : Input) : BitVec BinaryFloatFormat.binary64.width :=
  if n.val % 2 = 0 then 0x3fe0000000000000 else 0x3ff0000000000000

theorem source (n : Input) :
    mixed.term.Evaluates .x86_64 (bindings n) (.floatResult (.bitPattern (expected n).toNat)) := by
  have h := mixed.evaluates n
  change mixed.term.Evaluates _ _ (.floatResult (floatQuotientFormatsFor .x86_64 .binary64 .binary32
    (floatRingFormatsFor .x86_64 .sumOp .binary32 .binary64 (integerObservation .binary32 (n.val % 2))
      (.bitPattern 0x3ff0000000000000)) (.bitPattern 0x40000000))) at h
  unfold expected
  split
  · next even => rw [even] at h; exact h
  · have odd : n.val % 2 = 1 := by omega
    rw [odd] at h
    exact h

def checked : CheckedScalarExpr Scope bindings (.floating .binary64)
    (fun n => .bitPattern (expected n).toNat) := ⟨mixed.term, source⟩

open LeanC.Clight.ScalarModel
/-- p = n % 2. For every even n the division p / p must be skipped. -/
def testParity := parity.scalar.toFloat .binary32
abbrev isZero (n : Input) := classIsZero (observationClass .binary32 (integerObservation .binary32 (n.val % 2)))

theorem nonzero (i : {n // isZero n = false}) : i.val.val % 2 ≠ 0 := by
  intro eq
  have h := i.property
  unfold isZero at h
  rw [eq] at h
  contradiction

def oddParity := parity.atInputs (fun i : {n // isZero n = false} => i.val)
def ratio := oddParity.dividePromoted .quotient oddParity
  (fun i => ⟨nonzero i,fun eq => (nonzero i eq).elim⟩)

abbrev chosen := FloatControl.Computes.ifFloat testParity
  (.scalar ((ratio.scalar.toFloat .binary32).floatCast .binary64))
  ((FloatControl.Computes.scalar (two.scalar.floatCast .binary64)).atInputs
    (fun i : {n // isZero n = true} => i.val))
def guardedFloat := chosen.control

def guardedValue (n : Input) : FloatObservation :=
  if n.val % 2 = 0 then .bitPattern 0x4000000000000000 else .bitPattern 0x3ff0000000000000

theorem defined : FloatControl.Computes guardedFloat bindings guardedValue := by
  refine chosen.result ?_
  intro n
  dsimp only [guardedValue]
  by_cases even : n.val % 2 = 0
  · rw [even]
    rfl
  · have odd : n.val % 2 = 1 := by omega
    rw [odd]
    rfl

theorem guardReady : FloatControl.Prepared
    (((ScopedDraft.empty [CUInt64Type]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) guardedFloat bindings guardedValue :=
  defined.prepareConstant

/-- The two mixed operations include all operand conversions. The source
derivation fixes the charge before any target is selected. -/
theorem mixed_cost (n t m : Nat) :
    checked.term.expr.usage n t m ↔ t = 11 ∧ m = 0 :=
  (checked.term.scalarCost n).2.2 t m

theorem mixed_rejected (ctx : Scope) :
    ¬ checked.Prepared (ctx.requiring (fun work _ => ∀ n, work.val n ≤ 10)) := by
  intro h
  exact (by decide : ¬ 11 ≤ 10) (h.resources.accepted.2 0)

open LeanC.Native.IntegerCall

/-- The same mixed tree serves as a return over a U64 parameter. -/
def inputs (n : Input) : ParamValues [.u64] := singleton .u64 n.val

def returning : ScalarBodyFor [.u64] (.floating .binary64) inputs
    (fun n => .bitPattern (expected n).toNat) := by
  refine ⟨checked.term,fun n => ?_⟩
  have same : lookup (inputs n) 0 = bindings n := by
    funext i
    change (if i = 0 then some (IntKind.u64,convertInt .u64 n.val) else none) = _
    rw [convert_preserves n.property]
    rfl
  rw [same]
  exact checked.evaluates n

abbrev limits (work cells : Nat) := (ScopedDraft.empty [CUInt64Type]).requiring
  (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem return_fits (work cells : Nat) :
    returning.Prepared (limits work cells).forReturn ↔ 12 ≤ work ∧ 1 ≤ cells := by
  exact (scalar_fits_iff returning work cells).trans
    ⟨fun h => h.2,fun h => ⟨inferInstance,h⟩⟩

theorem return_ready : returning.Prepared (limits 12 1).forReturn :=
  (return_fits _ _).mpr ⟨Nat.le_refl _,Nat.le_refl _⟩

theorem too_small :
    checked.Prepared (limits 11 0) ∧
    ¬ returning.Prepared (limits 11 1).forReturn ∧
    ¬ returning.Prepared (limits 12 0).forReturn := by
  refine ⟨checked.prepare _ (.derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,fun n => ?_⟩)),?_,?_⟩
  · exact ⟨Nat.le_of_eq (checked.term.scalarCost n).1,Nat.le_of_eq (checked.term.scalarCost n).2.1⟩
  · rw [return_fits]; decide
  · rw [return_fits]; decide

abbrev slots := [CUInt64Type, CFunctionType (params .u64) false (CFloatType .F64)]
def ref : CVarRef (ScopedDraft slots) (CFunctionType (params .u64) false (CFloatType .F64)) :=
  ⟨1,rfl⟩

def actual : CheckedInteger (ScopedDraft slots) bindings (.fixed .u64) Subtype.val :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun i => i.property)

def invocation := (scalarDefinition returning return_ready).invoke ref rfl (terms .u64 actual.term.expr)

abbrev callerLimits (work cells : Nat) := (ScopedDraft.empty slots).requiring
  (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem call_fits (work cells : Nat) :
    CExpr.ResourceProof (callerLimits work cells) invocation ↔ 15 ≤ work ∧ 1 ≤ cells :=
  ⟨fun h => h.accepted.2 0,fun h => .derive ⟨trivial,fun _ => h⟩⟩

theorem call_ready : CExpr.ResourceProof (callerLimits 15 1) invocation :=
  (call_fits _ _).mpr ⟨Nat.le_refl _,Nat.le_refl _⟩

theorem actual_ready : Native.Control.Prepared (callerLimits 15 1) (.integer actual.term)
    bindings Subtype.val :=
  (Native.Control.Computes.integer actual).prepare (callerLimits 15 1)

/-- Every way of storing this expression in this context has the same
threshold. The exclusion direction covers all body constructors. -/
theorem body_fits_iff (work cells : Nat) :
    (∃ b : CFunc.Body.{0} [CUInt64Type] returning.term.expr,
      b.context = limits work cells) ↔ 12 ≤ work ∧ 1 ≤ cells := by
  rw [← return_fits]
  constructor
  · rintro ⟨body,same⟩
    rw [← same]
    exact ⟨(CExpr.ResourceProof.return_iff _ _).mpr body.admitted.2,inferInstance⟩
  exact fun h => ⟨.scalar h,rfl⟩

/-- Storing a guarded expression retains its evaluation proof. -/
abbrev guardBody := CFunc.Body.floating (defined.prepare
  (CExpr.constantLimits _).forReturn)

namespace MixedFrame

/-- The last parameter is unused. Its position still contributes one
source cell, a Clight parameter and two bytes to the allocated frame. -/
abbrev decls : List ScalarDecl :=
  [.floating .binary32,.integer (.fixed .u8),.floating .binary64,.integer (.fixed .u16)]

abbrev Inputs := ScalarDecl.Arguments decls

def tuple (x : BitVec 32) (n : UInt8) (limit : BitVec 64) (unused : UInt16) : Inputs
  | ⟨0,_⟩ => x
  | ⟨1,_⟩ => ⟨n.toNat,Int.natCast_nonneg _,Int.ofNat_lt.mpr n.toFin.isLt⟩
  | ⟨2,_⟩ => limit
  | ⟨3,_⟩ => ⟨unused.toNat,Int.natCast_nonneg _,Int.ofNat_lt.mpr unused.toFin.isLt⟩

instance : Nonempty Inputs := ⟨tuple 0 0 0 0⟩

def result (i : Inputs) : Int :=
  compareFormats .lessThan .binary64 .binary64
    (floatRingFormatsFor .x86_64 .sumOp .binary32 .binary64
      (.bitPattern (BitVec.toNat (i 0))) (integerObservation .binary64 (show {z // InRange .u8 z} from i 1).val))
    (.bitPattern (BitVec.toNat (i 2)))

/-- Read the actual parameters and compare their mixed sum to a bound.
The input family includes every bit pattern at both precisions. -/
def body : ScalarDecl.Body decls (.integer (.fixed .s32)) id result :=
  let x := CheckedScalarExpr.parameter (ds := decls) id 0
  let n := CheckedScalarExpr.parameter (ds := decls) id 1
  let limit := CheckedScalarExpr.parameter (ds := decls) id 2
  (x.floatArithmetic .sumOp (n.toFloat .binary64)).floatCompare .lessThan limit

abbrev limits (work cells : Nat) :=
  (ScopedDraft.empty (decls.map ScalarDecl.type)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem ready : body.Prepared (limits 11 4).forReturn := body.prepare _

theorem constant : body.Prepared (CExpr.constantLimits _).forReturn :=
  body.prepareReturnConstant

theorem admission (work cells : Nat) :
    body.Prepared (limits work cells).forReturn ↔ 11 ≤ work ∧ 4 ≤ cells :=
  (body.return_fits_iff work cells).trans
    ⟨fun h => h.2,fun h => ⟨inferInstance,h⟩⟩

theorem finite (unused : UInt16) :
    result (tuple 0x3f000000 1 0x4000000000000000 unused) = 1 := by
  change result (tuple 0x3f000000 1 0x4000000000000000 0) = 1
  decide +kernel

theorem unordered (unused : UInt16) :
    result (tuple 0x7fc00001 1 0x4000000000000000 unused) = 0 := by
  change result (tuple 0x7fc00001 1 0x4000000000000000 0) = 0
  decide +kernel

end MixedFrame

end Examples.NativeScalar

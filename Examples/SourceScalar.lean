import LeanC.FloatControl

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
def selectWide := Control.select (.integer input.term) (.integer input.term) (.integer fallback.term)
def result (n : Input) : Int := if n.val = 0 then 18446744073709551615 else n.val

theorem selected (n : Input) : Control.EvalIn (bindings n) selectWide (result n) 1 := by
  have arg := Control.EvalIn.checked input n
  unfold result selectWide
  split
  next zero =>
    rw [zero] at arg
    exact .selectNo arg (.checked fallback n)
  next nz =>
    rw [← convert_preserves n.property]
    exact .selectYes arg nz arg

theorem prepared : Control.Prepared
    (((ScopedDraft.empty [CUInt64Type]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) selectWide bindings result :=
  selectWide.prepareConstant (fun i => ⟨_,selected i⟩)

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

/-- p = n % 2. For every even n the division p / p must be skipped. -/
def guardedFloat :=
  FloatControl.ifFloat (parity.scalar.toFloat .binary32).term
    (.scalar (.floatCast .binary64 (.fromInteger .binary32
      (.integer (.division .quotient .u64 rfl parity.term parity.term)))))
    (.scalar (.floatCast .binary64 two.scalar.term))

def guardedValue (n : Input) : FloatObservation :=
  if n.val % 2 = 0 then .bitPattern 0x4000000000000000 else .bitPattern 0x3ff0000000000000

theorem defined (n : Input) : guardedFloat.Evaluates (bindings n) (guardedValue n) := by
  have test := (parity.scalar.toFloat .binary32).evaluates n
  change ScalarTerm.Evaluates _ _ _ (.floatResult (integerObservation .binary32 (n.val % 2))) at test
  unfold guardedValue guardedFloat
  split
  · next even =>
      rw [even] at test
      exact .ifFloatNo test (by decide) (.scalar (.floatCast _ (two.scalar.evaluates n)))
  · have odd : n.val % 2 = 1 := by omega
    have arg := parity.evaluates n
    rw [odd] at test arg
    have safe : DivisionSafe .u64 1 1 := ⟨by decide, fun _ => by decide⟩
    exact .ifFloatYes test (by decide) (.scalar (.floatCast .binary64 (.fromInteger .binary32
      (.integer (.division .quotient rfl arg arg safe)))))

theorem guardReady : FloatControl.Prepared
    (((ScopedDraft.empty [CUInt64Type]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) guardedFloat bindings guardedValue :=
  guardedFloat.prepareConstant defined

/-- The two mixed operations include all operand conversions. The source
derivation fixes the charge before any target is selected. -/
theorem mixed_cost (n t m : Nat) :
    checked.term.expr.usage n t m ↔ t = 11 ∧ m = 0 :=
  (checked.term.scalarCost n).2.2 t m

theorem mixed_rejected (ctx : Scope) :
    ¬ checked.Prepared (ctx.requiring (fun work _ => ∀ n, work.val n ≤ 10)) := by
  intro h
  exact (by decide : ¬ 11 ≤ 10) (h.resources.accepted.2 0)

end Examples.NativeScalar

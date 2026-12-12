import Examples.NativeControl

namespace Examples.NativeScalar
open Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Native LeanC.Clight.IntegerModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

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

/-- The actual exported code produces exactly 0.5 for even inputs and
1.0 for odd inputs, independently of the initial memory. -/
theorem mixed_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) ge e m :
    ExactValue ge e le m (certifyScalarExpr checked).val (floatValue .binary64 (expected n)) := by
  obtain ⟨bits, rep, run⟩ := (certifyScalarExpr checked).property.evaluate n
  have eq : expected n = bits := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  rw [eq]
  exact run init ge e m

end Examples.NativeScalar

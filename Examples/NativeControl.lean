import Examples.NativeAllocation
import LeanC.Native.ControlUsage

namespace Examples.NativeControl
open Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- n && (n / n). The division would be undefined at the one input that skips it. -/
def guarded : Control (.binop CLandOp.land count.term.toExpr
    (.binop CDivOp.div count.term.toExpr count.term.toExpr)) :=
  .land (.ofI32 count.term) (.ofI32 (.div count.term count.term))

def result (n : Input) : Int := if n.val = 0 then 0 else 1
def tests (n : Input) : Nat := if n.val = 0 then 1 else 2

theorem guarded_source (n : Input) :
    Control.Eval (bindings n) guarded (result n) (tests n) := by
  have input := count.evaluates n
  unfold guarded result tests
  by_cases zero : n.val = 0
  · rw [ite_eq_left zero, ite_eq_left zero]
    have hx : (n.val : Int) = 0 := by omega
    rw [hx] at input
    exact .andSkip (.leaf input)
  · rw [ite_eq_right zero, ite_eq_right zero]
    have nz : (n.val : Int) ≠ 0 := by omega
    have one : (n.val : Int).tdiv n.val = 1 := by
      change ((n.val / n.val : Nat) : Int) = 1
      rw [Nat.div_self (by omega : 0 < n.val)]
      rfl
    have ok : I32DivisionDefined n.val n.val := ⟨nz, by rw [one]; rfl⟩
    have div := I32EvaluatesIn.div input input ok
    rw [one] at div
    exact .andRight (.leaf input) nz (.leaf div)

private theorem input_choice (n : Input) {v : Bool}
    (h : (Control.ofI32 count.term).takes (Control.signedBindings (bindings n)) v) :
    v = decide (n.val ≠ 0) := by
  obtain ⟨x,tests,run,rfl⟩ := h
  obtain ⟨src,source,included⟩ := run.leaf_input
  cases source with
  | var ref initialized =>
    have hx := included _ _ initialized
    change some (IntegerModel.IntKind.s32, (n.val : Int)) = some (_,x) at hx
    have eq := (Prod.mk.inj (Option.some.inj hx)).2
    simp [← eq]

/-- The same input selects the value and determines the cost in LeanC. -/
theorem guarded_work (n : Input) (size t m : Nat) :
    guarded.pathCost (Control.signedBindings (bindings n)) size t m ↔
      t = (if n.val = 0 then 2 else 5) ∧ m = 0 := by
  have exactCost : ∀ t m, guarded.pathCost (Control.signedBindings (bindings n)) size t m →
      t = (if n.val = 0 then 2 else 5) ∧ m = 0 := by
    rintro _ _ ⟨_,_,_,_,⟨_,_,_,_,⟨rfl,rfl⟩,arm,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩
    rcases arm with ⟨yes,div⟩ | ⟨no,rfl,rfl⟩
    · have nz := (decide_eq_true_iff.mp (input_choice n yes).symm)
      obtain ⟨_,_,_,_,⟨_,_,_,_,⟨rfl,rfl⟩,right,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩ := div
      rcases right with ⟨rfl,rfl⟩ | ⟨bad,_⟩
      · rw [ite_eq_right nz]; exact ⟨rfl,rfl⟩
      · cases bad
    · have zero := (input_choice n no).symm
      simp at zero
      rw [ite_eq_left zero]
      exact ⟨rfl,rfl⟩
  refine ⟨exactCost t m, ?_⟩
  obtain ⟨w,c,path,_⟩ := (guarded_source n).pathCost size
  obtain ⟨rfl,rfl⟩ := exactCost w c path
  rintro ⟨rfl,rfl⟩
  exact path

theorem fresh (n : Input) : Control.Fresh (tempId 1) (bindings n) := by
  intro i z h
  change (if i = 0 then some (n.val : Int) else none) = some z at h
  split at h
  · subst i; decide
  · contradiction

/-- Two transitions at zero, three otherwise. The original temporary, memory
and continuation are preserved, and every run of that length agrees. -/
theorem guarded_exact (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) (xi : ExternalCalls)
    (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge (tests n + 1)
      (.State fn (guarded.certify (tempId 1)).val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (result n)) le) m := by
  have cert := (guarded.certify (tempId 1)).property
  have run := cert.execute (guarded_source n) (fresh n) (inputs_match n init)
  exact (run.2.2.2 xi ge fn k e m).exact tr last

end Examples.NativeControl

namespace Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev Scope := ScopedDraft [CUInt64Type]
abbrev Input := {x : Int // InRange .u64 x}
def bindings (n : Input) : IntegerBindings := fun i =>
  if i = 0 then some (.u64, n.val) else none

def input : CheckedInteger Scope bindings (.fixed .u64) Subtype.val :=
  .temp _ ⟨0, rfl⟩ (fun _ => rfl) (fun x => x.property)

theorem fresh (n : Input) : Control.FreshFor (tempId 1) (bindings n) := by
  intro i kind x h
  unfold bindings at h
  split at h
  · subst i; decide
  · contradiction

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

def exported := selectWide.certifyFor (tempId 1) (bindings := bindings)
  (value := result) (tests := fun _ => 1) selected fresh

/-- Every nonzero U64, including 2^32, keeps its high bits in the result.
Zero selects the conversion of signed -1. Both paths take two transitions. -/
theorem selected_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge 2 (.State fn exported.val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (intValue .u64 (result n)) le) m :=
  ((exported.property n).2.2 init).2.2.2 xi ge fn k e m |>.exact tr last

def guarded := Control.land (.integer input.term)
  (.integer (.division .quotient .u64 rfl input.term input.term))

theorem guarded_source (n : Input) : Control.EvalIn (bindings n) guarded
    (if n.val = 0 then 0 else 1) (if n.val = 0 then 1 else 2) := by
  have arg := Control.EvalIn.checked input n
  unfold guarded
  by_cases zero : n.val = 0
  · rw [ite_eq_left zero, ite_eq_left zero]
    rw [zero] at arg
    exact .andSkip arg
  · rw [ite_eq_right zero, ite_eq_right zero]
    have safe : DivisionSafe .u64 n.val n.val := ⟨zero, fun eq => zero eq |>.elim⟩
    have div := IntegerTerm.Evaluates.division .quotient rfl (input.evaluates n) (input.evaluates n) safe
    change IntegerTerm.Evaluates _ _ (n.val.tdiv n.val) at div
    rw [Int.tdiv_self zero] at div
    exact .andRight arg zero (.integer div)

def guardedCode := guarded.certifyFor (tempId 1) (bindings := bindings)
  (value := fun n => if n.val = 0 then 0 else 1)
  (tests := fun n => if n.val = 0 then 1 else 2) guarded_source fresh

/-- The high word alone controls the branch. The short-circuited operand
is a signed 64-bit division with a zero denominator. -/
def high : CheckedInteger Scope bindings (.fixed .s64) (fun _ => 4294967296) := .literal _ _
def skipped := Control.lor (.integer high.term)
  (.integer (.division .quotient .s64 rfl high.term (.literal .s64 0 (by decide))))
theorem skipped_source (n : Input) : Control.EvalIn (bindings n) skipped 1 1 :=
  .orSkip (.checked high n) (by decide)

def byte : CheckedInteger Scope bindings (.fixed .u8) (fun _ => 255) := .literal _ _
def promoted := Control.select (.integer input.term) (.integer byte.term) (.integer byte.term)

theorem byte_result (n : Input) : Control.EvalIn (bindings n) promoted 255 1 := by
  have arg := Control.EvalIn.checked input n
  by_cases zero : n.val = 0
  · rw [zero] at arg
    exact .selectNo arg (.checked byte n)
  · exact .selectYes arg zero (.checked byte n)

theorem promoted_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) :
    Control.Result (bindings n) .s32 255 1 (tempId 1) (promoted.certify (tempId 1)).val le :=
  (promoted.certify (tempId 1)).property.executeIn (byte_result n) (fresh n) init

end Examples.NativeControl.Wide

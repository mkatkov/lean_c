import LeanC.ControlConstruction
import LeanC.OperationSequence
import LeanC.Clight.Scalar

namespace Examples.ClightAllocation
open LeanC LeanC.Clight

abbrev Scope := ScopedDraft [CInt32Type]
abbrev Input := { n : Nat // n ≤ 2147483647 }
def inputRef : CVarRef Scope CInt32Type := ⟨0, rfl⟩

private theorem fits (n : Input) (k : Nat) (h : k ≤ n.val) :
    intFits .I32 true (k : Int) = true := by
  have upper := n.property
  simp [intFits, intMinMax]
  omega

def bindings (n : Input) : I32Bindings Scope :=
  I32Bindings.empty.set inputRef n.val (fits n n.val (Nat.le_refl _))

def count : CheckedI32 bindings (fun n => (n.val : Int)) :=
  .temp inputRef (fun _ => rfl)

def payload : CheckedI32 bindings (fun n => ((n.val % 127 : Nat) : Int)) :=
  count.rem (.literal 127 rfl)
    (fun n => ⟨by decide, fits n _ (Nat.div_le_self n.val 127)⟩)

/-- The conversion at the byte store preserves this particular payload for
every input, by the same narrowing law as an explicit byte cast. -/
theorem payload_narrow_exact (n : Input) :
    Model.wordValue (bindings n).lookup (CheckedScalar.ofI32 payload).narrow.tree.word =
      some ((n.val % 127 : Nat) : Int) := by
  apply (CheckedScalar.ofI32 payload).narrow_preserves n
  have := Nat.mod_lt n.val (by decide : 0 < 127)
  dsimp
  omega

/-- Both operands meet the source limits before either compiler runs. -/
instance : Nonempty Input := ⟨⟨0,by decide⟩⟩

theorem count_resources :
    CExpr.ResourceProof (CExpr.constantLimits [CInt32Type]) (CheckedScalar.ofI32 count).expr :=
  sourceResources

theorem byte_resources :
    CExpr.ResourceProof (CExpr.constantLimits [CInt32Type]) (CheckedScalar.ofI32 payload).narrow.expr :=
  sourceResources

end Examples.ClightAllocation

namespace Examples.NativeControl
open Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native

def quotient := I32.div count.term count.term

/-- No output function or resource context can certify this division
on the entire input domain. Zero belongs to that domain. -/
theorem unguarded_rejected (ctx : Scope) (f : Input → Int) :
    ¬ quotient.toExpr.DefinedI32 ctx bindings f := by
  intro h
  have impossible := (h.value ⟨0,by decide⟩).agrees
  change (none : Option Int) = some _ at impossible
  contradiction

/-- n && (n / n). Only a selected right operand needs a value. -/
def guarded := Control.land (.ofI32 count.term) (.ofI32 quotient)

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

theorem divisionReady :
    Control.Prepared (CExpr.constantLimits [CInt32Type]) guarded
      (fun n => Control.signedBindings (bindings n)) result :=
  guarded.prepareConstant fun n => ⟨tests n,guarded_source n⟩

end Examples.NativeControl

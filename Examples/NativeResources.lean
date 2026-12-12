import Examples.NativeComposite

namespace Examples.NativeResources
open LeanC LeanC.Native LeanC.Native.Resource
open Examples.NativeControl.Wide
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0 Eapp)

/-- Input size is the width of this fixed-width register, in bits. -/
def size (_ : Input) := 64

def basic := certifyScalarIn (ScopedDraft.empty [CUInt64Type]) .nil size
  Examples.NativeScalar.checked (tempId 1) fresh

theorem mandatory (n : Nat) :
    basic.time.val n = 1 ∧ basic.space.peak.val n = 0 ∧ basic.space.retained.val n = 0 :=
  ⟨rfl, rfl, rfl⟩

/-- An extension lives entirely in this client. -/
structure EventLimit where
  count : Nat

instance : CResourceType EventLimit where isResourceType := True
instance : CResource EventLimit where
  zero := ⟨0⟩
  seqCombine a b := ⟨a.count + b.count⟩
  branchCombine a b := ⟨max a.count b.count⟩

def observable : Law EventLimit where
  holds v _ _ xs _ := (events xs).length ≤ v.count
  seq _ _ _ := by
    intro _ _ _ _ _ h k
    rw [events_append, Eapp]
    erw [List.length_append]
    exact Nat.add_le_add h k
  branch _ _ _ := by
    intro _ _ _ h
    cases h with
    | inl a => exact Nat.le_trans a (Nat.le_max_left _ _)
    | inr b => exact Nat.le_trans b (Nat.le_max_right _ _)

abbrev quiet := CContext.setResource (ScopedDraft.empty [CUInt64Type]) (EventLimit.mk 0)
abbrev extra : Rules quiet.rs := .cons observable .nil

-- Before supplying a proof for the resource, certification must fail.
example : True := by
  fail_if_success have _ := certifyScalarIn quiet extra size Examples.NativeScalar.checked (tempId 1) fresh
  trivial

instance (cap : EventLimit) : PureLaw observable cap where
  sound _ _ h := by
    change (events _).length ≤ cap.count
    rw [h.silent]
    exact Nat.zero_le _

def monitored := certifyScalarIn quiet extra size Examples.NativeScalar.checked (tempId 1) fresh

def conditional := certifyControlIn quiet extra size (bindings := bindings)
  (answer := result) (tests := fun _ => 1) selectWide (tempId 1) selected fresh

/-- The additional proof leaves the actual generated code unchanged. -/
theorem same_code : monitored.code = basic.code := rfl

theorem conditional_bounds (i : Input) le (init : IntegerMatches (bindings i) le) xi ge fn k e m :
    let start := state.State fn conditional.code k e le m
    Total xi ge start fun xs last =>
      Budget start xs last (conditional.time.val (size i)) 0 0 ∧ (events xs).length = 0 := by
  apply (conditional.guarantees i xi ge fn k e le m init).weaken
  intro xs last h
  exact ⟨h.2.1, Nat.eq_zero_of_le_zero h.2.2.1⟩

end Examples.NativeResources

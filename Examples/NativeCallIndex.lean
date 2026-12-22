import Examples.NativeArguments
import Examples.SourceCall
import LeanC.Native.CallIndex

namespace Examples.SourceCall
open LeanC LeanC.Native LeanC.Native.Resource
open Examples.NativeArrayField
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def size (_ : Input) := 32
def call := (callReady.covered size .nil (tempId 3)).deliver
def delivered (vs : Values) := ((ready vs).covered size .nil).deliver

theorem exact_code (vs : Values) :
    (delivered vs).val = ((ready vs).assign size .nil).code := rfl

theorem target_costs (vs : Values) (n : Nat) :
    let c := (ready vs).assign size .nil
    c.steps.val n = 11 ∧ c.space.peak.val n = 1 ∧ c.space.retained.val n = 0 :=
  ⟨rfl,rfl,rfl⟩


open Examples.NativeResources (EventLimit observable)

abbrev quiet := CContext.setResource limits (EventLimit.mk 0)
abbrev rules : Rules quiet.rs := .cons observable .nil

theorem monitored (vs : Values) :
    selectedArray.PreparedCall quiet (fun _ j => some (data vs j)) guardIndex
      bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i)) := by
  have h := ready vs
  exact ⟨⟨⟨h.call.arg.resources.transfer rfl,h.call.arg.domain,h.call.arg.defined⟩,
    h.call.resources.transfer rfl,(fun _ => True.intro)⟩,h.selected,h.read,h.resources.transfer rfl⟩

private theorem tick (n : Nat) : Tick (required rules) (withExtras oneStepCosts quiet.store) n := by
  intro s t same
  have h := standard_tick n s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

local instance (b : Nat) : Supports (Parameters.frameHistory b) rules quiet.store :=
  inferInstanceAs (Supports (Parameters.frameHistory b) Examples.NativeVolatile.rules
    (Examples.NativeVolatile.ctx 0).store)

def checkedRead (vs : Values) := ((monitored vs).covered size rules tick).deliver

theorem same_code (vs : Values) : (checkedRead vs).val = (delivered vs).val := rfl

end Examples.SourceCall

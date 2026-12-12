import Examples.NativeArrayAfter

namespace Examples.NativeGrowth
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

section
open Examples.NativeVolatile (rules Ready)
open Examples.NativeBinary (calculation lhs rhs ready)
open Examples.NativeArguments (linkedEnv)
open Examples.NativeResources (EventLimit)

def callSteps (op : RingOp) : CostSpec StepCost .time TimeComplexity_O1 (calculation op).steps :=
  ⟨fun _ => 55,rfl,BigO.const_le_one _ (K := 55) (fun _ => Nat.le_refl _)⟩

def callSpace (op : RingOp) : CostSpec Storage .memory MemoryComplexity_O1 (calculation op).space :=
  ⟨fun _ => 3,rfl,BigO.const_le_one _ (K := 3) (fun _ => Nat.le_refl _)⟩

/-- The extension uses its own projection. No new resource axis or
HasCost instance is required to state a growth bound for events. -/
theorem event_bound :
    ∃ cap, ∀ n s xs t, rules.Holds (BinaryInteger.context lhs rhs).store n s xs t →
      (events xs).length ≤ cap * max (g1 n) 1 :=
  Rules.measure_bound (rules := rules) (values := (BinaryInteger.context lhs rhs).store)
    .head (fun (v : EventLimit) _ => v.count) (fun _ xs _ => (events xs).length)
    (fun _ _ _ _ h => h) (BigO.const_le_one _ (K := 9) (fun _ => Nat.le_refl _))

/-- The same execution satisfies the original arithmetic postcondition,
the exact limits and all three constant upper bounds. -/
theorem nested (op : RingOp) :
    ∃ steps peak cap : Nat, ∀ m, Ready linkedEnv empty_env m →
      ∀ xi caller k le, let start := state.State caller (calculation op).code k empty_env le m
        Total xi linkedEnv start fun xs last =>
          (∃ le' after, last = .State caller .Sskip k empty_env le' after ∧
            (BinaryInteger.ring (k := .u32) op rfl).Result lhs rhs (tempId 14) () le m
              (events xs) le' after) ∧
          Budget start xs last 55 3 0 ∧ (events xs).length ≤ 9 ∧
          Budget start xs last steps peak 0 ∧ (events xs).length ≤ cap := by
  obtain ⟨steps,peak,cost⟩ := (calculation op).lowering_complexity (callSteps op) (callSpace op)
  obtain ⟨cap,limit⟩ := event_bound
  refine ⟨steps,peak,cap,?_⟩
  intro m input xi caller k le start
  apply (cost () xi linkedEnv caller k empty_env le m ⟨ready input xi le,?_⟩).weaken
  · rintro xs last ⟨out,budget,more,_,bigger⟩
    have eventsBound := limit _ _ _ _ more
    change Budget start xs last (steps * 1) (peak * 1) (peak * 1) at bigger
    change (events xs).length ≤ cap * 1 at eventsBound
    simp only [Nat.mul_one] at bigger eventsBound
    exact ⟨out,budget,more.1,⟨bigger.time,bigger.space,budget.exit⟩,eventsBound⟩
  · intro _ _ _ _ _ _ _ _ _ _
    exact ⟨_,rfl⟩

end

section
open Examples.NativeHeap

def heapTime : CostSpec StepCost .time TimeComplexity_O1 ⟨fun _ => 21⟩ :=
  ⟨fun _ => 21,rfl,BigO.const_le_one _ (K := 21) (fun _ => Nat.le_refl _)⟩

def heapSpace : CostSpec Storage .memory (MemoryComplexity_poly 1)
    ⟨⟨fun n => n * 2 + 8⟩,⟨fun _ => 0⟩⟩ := by
  refine ⟨fun n => n * 2 + 8,rfl,10,1,?_⟩
  intro n hn
  change n * 2 + 8 ≤ 10 * max (n ^ 1) 1
  rw [Nat.pow_one]
  omega

/-- Size counts the requested U16 elements. This is
a family of closed harnesses for the same allocation body. -/
theorem heap :
    ∃ steps factor : Nat, ∀ (n : Input) (xi : ExternalCalls) s,
      initial_state (harness n) s →
      Total xi (envOf n) s fun xs last =>
        final_state last (answer n) ∧ events xs = E0 ∧
        Budget s xs last 21 (n.val.toNat * 2 + 8) 0 ∧
        Budget s xs last steps (factor * n.val.toNat) 0 := by
  obtain ⟨steps,factor,bound⟩ := Budget.complexity heapTime heapSpace
  refine ⟨steps,factor,?_⟩
  intro n xi s init
  apply (all_starts n xi init).record.weaken
  rintro xs last ⟨actual,final,silent,budget⟩
  have growth := bound n.val.toNat _ _ _ _ _ actual budget
  change Budget s xs last (steps * 1) (factor * max (n.val.toNat ^ 1) 1) _ at growth
  rw [Nat.mul_one,Nat.pow_one,Nat.max_eq_left (by omega : 1 ≤ n.val.toNat)] at growth
  exact ⟨final,silent,budget,growth.time,growth.space,budget.exit⟩

end
end Examples.NativeGrowth

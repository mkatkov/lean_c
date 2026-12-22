import Tests.TestLibcPrice
import Tests.TestAllocationLifetimeHistory

/-! Two implications that a general composition rule must justify.
Can a measured call use a size unrelated to the count value? Can a
uniform resource price recover space freed between two allocations? -/
namespace Tests.CompositionAudit
open LeanC Tests.LibcRegistry Tests.LibcPrice

/-- A length-one call has a valid count witness and a fully covered
one-load price. The standard cap evaluated at zero passes independently.
Evaluating the same cap at the witnessed size rejects the call. -/
theorem independent_checks (client : CProgram.{0}) :
    let c := caller client 0 8 4 1 2
    count client (env client 1) 1 ∧
    CExpr.ResourceProof c (source client) ∧
    c.coversCall (callerScope client) (site client) (body 1) ∧
    exprTimeFn (source client) 1 = 18 ∧
    ¬ CExpr.ResourceProof (caller client 1 8 4 1 2) (source client) := by
  intro c
  refine ⟨(count_iff client 1 1 (by decide)).mpr rfl,
    (expression_iff client 0 8 4 1 2).mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩,
    ⟨trivial,?_⟩,rfl,?_⟩
  · change (body 1 (prices client 1)).val ≤ ((prices client 1).invoke _ (site client)).val
    rw [reprice]
    simp [prices]
  · intro h
    have tooSmall : 18 ≤ 8 := ((expression_iff ..).mp h).1
    contradiction

/-- The strengthened rule fixes all three caps at the witnessed length. -/
theorem actual_caps (client : CProgram.{0}) (size time space cap : Nat) :
    Search client (env client 1) size time space cap ↔
      size = 1 ∧ 18 ≤ time ∧ 4 ≤ space ∧ 2 ≤ cap := by
  rw [search_iff,count_iff client 1 size (by decide)]
  omega

theorem repaired (client : CProgram.{0}) :
    (¬ ∃ size, Search client (env client 1) size 8 4 2) ∧
      Search client (env client 1) 1 18 4 2 := by
  refine ⟨?_,(actual_caps ..).mpr (by decide)⟩
  rintro ⟨size,h⟩
  exact (by decide : ¬ 18 ≤ 8) ((actual_caps ..).mp h).2.1

open CResource

/-- If a zero prefix covers the second operation, inserting a release with a
fixed charge between two grants can never make a previously rejected pair
fit. No associativity or commutativity is required. -/
theorem remove_release {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (first release second cap : R)
    (zeroPrefix : law.covers second (seqCombine zero second))
    (paid : law.covers (seqCombine first (seqCombine release second)) cap) :
    law.covers (seqCombine first second) cap :=
  law.trans (law.seq (law.refl first)
    (law.trans zeroPrefix (law.seq (law.empty release) (law.refl second)))) paid

open LeanC.Native LeanC.Native.Resource LeanC.Native.AllocationHistory
open Examples.NativeAdmission (Input decision)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

/-- The actual Clight histories of the two schedules distinguish them at
one grant's peak. A fixed, context-independent charge per operation with
the stated law cannot decide both caps exactly. -/
theorem release_sensitive {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (first release second cap : R)
    (zeroPrefix : law.covers second (seqCombine zero second))
    {i : Input} (on : decision i ≠ 0) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let size := i.1.val.toNat * 2 + 8
    let start := fun c => state.State fn (.Ssequence Examples.NativeAdmission.code c)
      k empty_env (Examples.NativeAdmission.inputs i) m
    ∃ xs ys s t,
      Actual xi Heap.allocatorGlobals (start Examples.NativeAdmission.code) xs s ∧
      Actual xi Heap.allocatorGlobals (start (.Ssequence TestAllocationLifetimeHistory.dropCode
        Examples.NativeAdmission.code)) ys t ∧
      ¬ ((law.covers (seqCombine first second) cap ↔ Fits m xs size) ∧
         (law.covers (seqCombine first (seqCombine release second)) cap ↔ Fits m ys size)) := by
  obtain ⟨xs,ys,s,t,left,right,_,_,high,low⟩ :=
    TestAllocationLifetimeHistory.schedules on m xi fn k
  refine ⟨xs,ys,s,t,left,right,?_⟩
  rintro ⟨a,b⟩
  exact high (a.mp (remove_release law first release second cap zeroPrefix (b.mpr low)))

/- The model bounds paths from above. Equality on particular executions
requires evidence beyond the order used to check the cap. -/
open CExpr

variable {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (prices : SourceCharges R)

theorem equality_forces_zero (eq : ∀ a b, law.covers a b → a = b) (v : R) :
    v = CResource.zero :=
  (eq _ _ (law.empty v)).symm

theorem invoke_paths {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {ts : List Type}
    {params : CVarScope ts} (ref : CVarRef Γ (CFunctionType params false α))
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i))
    (dt dm : Nat → Nat) :
    let call := CExpr.invoke ref args dt dm
    (localPaths law prices call).has CResource.zero ∧
      (localPaths law prices call).has (localCharge prices call) :=
  ⟨law.empty _, law.refl _⟩

end Tests.CompositionAudit

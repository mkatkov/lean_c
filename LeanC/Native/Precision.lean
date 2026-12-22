import LeanC.Contract.Precision
import LeanC.Native.IntegerCall
import LeanC.Native.FrameExact

namespace LeanC.Native
open LeanC.Clight LeanC.Contracts.Scalar Parameters Resource Aggregate
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- An internal call has to enter its body before it can return. -/
theorem Resource.Returns.entry_return_le {xi : ExternalCalls} {ge : genv} {m : mem}
    {fn : function} {args n} {post : ReturnPost} {time : StepCost} {peak kept : CellCost}
    (h : Returns standard (costs time peak kept) n xi ge (.Internal fn) args m post) :
    2 ≤ time.val n := by
  cases h .Kstop rfl with
  | done endState =>
    obtain ⟨⟨_,_,eq,_⟩,_⟩ := endState
    cases eq
  | step progress all =>
    obtain ⟨tr,t,enter⟩ := progress
    cases all tr t enter with
    | done endState =>
      obtain ⟨⟨_,_,eq,_⟩,_⟩ := endState
      cases eq
      cases enter
    | step progress' all' =>
      obtain ⟨tr',t',edge⟩ := progress'
      obtain ⟨xs,_,_,_,paid⟩ := (all' tr' t' edge).execution
      have lower := (standard_iff.mp paid).time
      change xs.length + 2 ≤ time.val n at lower
      omega

namespace IntegerCall
variable {ds : List ScalarDecl} {d : ScalarDecl} {J : Type}
    {args : J → ScalarDecl.Arguments ds} {out : J → d.Value}
    {ctx : ScopedDraft (ds.map ScalarDecl.type)} {b : ScalarDecl.Body ds d args out}
    {c : Spec ds d}

/-- For the delivered function and any admitted tuple the two optional
source clauses are equivalent to the target return judgment at those caps.
The original source contract and its context remain required. -/
theorem ParameterImplementation.precise_iff
    (h : CFunc.VerifiedParameters ctx c b) {fn : function}
    (checked : ParameterImplementation b h.prepared fn)
    (i : J) (xi : ExternalCalls) (g : genv) (m : mem) (n steps bytes : Nat) :
    CFunc.VerifiedParameters ctx (precise c steps bytes) b ↔
      Returns standard (Resource.costs ⟨fun _ => steps⟩ ⟨fun _ => bytes⟩ CResource.zero)
        n xi g (.Internal fn) (actuals (frameBindings id (args i) 0)) m
        (fun tr v after => tr = E0 ∧ ScalarResult d (d.observe (out i)) v ∧
          v = scalarDatum d.kind (d.stored (out i)) ∧
          Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  rw [Contracts.Scalar.precise_iff]
  constructor
  · rintro ⟨_,time,space⟩ k hk
    apply Total.weaken (checked.returns i xi g m n k hk)
    rintro xs last ⟨post,paid⟩
    exact ⟨post,standard_iff.mpr ((standard_iff.mp paid).relax time space (Nat.le_refl _))⟩
  · intro run
    refine ⟨h,run.entry_return_le,?_⟩
    have frame := run.frame_le
    rw [checked.code] at frame
    change frameBytes g (frameLocals id ds 0 ++ []) ≤ bytes at frame
    rwa [List.append_nil,frame_size] at frame

end IntegerCall
end LeanC.Native

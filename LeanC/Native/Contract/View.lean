import LeanC.Contract.Table
import LeanC.Native.StaticConstruction

/-! The result, contents and external trace at the table function boundary. -/
namespace LeanC.Native.ContractView
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.Resource LeanC.Contracts LeanC.Contracts.Table
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int} {body : Returning lit update observe}
    {need : SourceRequirement}

abbrev View (lit : CheckedStaticLiteral) := Behavior Unit Int (Contents lit) trace

def project (source : TableRun lit → Prop) : View lit :=
  fun r => ∃ h, source ⟨(),r.initial,r.result,r.final,h⟩ ∧ r.history = E0

/-- Decode the actual returned I32 and the complete contents of the
original block. The predicate imposes no source result or trace. -/
def observed (ready : Admitted body need) (slots : Nat) (xi : ExternalCalls)
    (pre : Contents lit → Prop) : View lit :=
  let ge := globalenv (Copy.linked slots ready)
  let table := poolId slots 0
  fun r => pre r.initial ∧ InRange .s32 r.result ∧ ∃ m after n,
    Initialized ge table lit.source m (tempId 0) r.initial ∧
    starN (step1 xi) ge n (.Callstate (.Internal (Copy.fn ready table)) [] .Kstop m)
      r.history (.Returnstate (intValue .s32 r.result) .Kstop after) ∧
    Initialized ge table lit.source after (tempId 0) r.final

private theorem decode {k x y} (hx : InRange k x) (hy : InRange k y)
    (eq : intValue k x = intValue k y) : x = y := by
  have same := observe_int hx
  rw [eq,observe_int hy] at same
  exact Option.some.inj same.symm

private theorem execution (ready : Admitted body need) (slots : Nat) (xi : ExternalCalls)
    {m s} (init : Initialized (globalenv (Copy.linked slots ready)) (poolId slots 0)
      lit.source m (tempId 0) s) :
    let ge := globalenv (Copy.linked slots ready)
    let id := poolId slots 0
    Total xi ge (.Callstate (.Internal (Copy.fn ready id)) [] .Kstop m) fun xs last =>
      ∃ after, last = .Returnstate (intValue .s32 (body.run s).2) .Kstop after ∧
        events xs = E0 ∧ Initialized ge id lit.source after (tempId 0) (body.run s).1 := by
  let ctx : DraftCtx := {emptyDraft with requiresCost := need}
  apply Total.weaken (Copy.returns (ctx := ctx) ready .nil (standard_tick 0) init xi .Kstop rfl)
  rintro xs _ ⟨⟨_,after,rfl,quiet,stores,rfl⟩,_⟩
  exact ⟨after,rfl,quiet,Copy.contents_after body.action ready.writable init stores⟩

theorem exact_view (ready : Admitted body need) (slots : Nat) (xi : ExternalCalls)
    (pre : Contents lit → Prop) (valid : ∀ s, pre s → Valid lit s) :
    observed ready slots xi pre = project (runs body pre) := by
  funext r
  apply propext
  constructor
  · rintro ⟨allowed,range,m,after,n,init,path,last⟩
    have total := execution ready slots xi init
    obtain ⟨xs,_,_,quiet,_,eq,silent,final⟩ := total.all_returns (by
      rintro _ _ ⟨_,rfl,_⟩
      exact ⟨_,.intro _ _⟩) path (.intro _ _)
    obtain ⟨value,rfl⟩ := state.Returnstate.inj eq |>.imp_right And.right
    have same := decode range (result_range body _) value
    have cells : r.final = (body.run r.initial).1 :=
      funext fun j => decode (last.range j) (final.range j)
        (Option.some.inj ((last.read j).symm.trans (final.read j)))
    refine ⟨destinations body.action,⟨_,allowed,?_⟩,quiet.symm.trans silent⟩
    rw [same,cells]
  · rintro ⟨h,⟨s,hs,eq⟩,quiet⟩
    obtain ⟨_,rfl,value,cells,_⟩ := Run.mk.inj eq
    obtain ⟨m,init⟩ := Copy.covers ready slots _ (valid _ hs)
    obtain ⟨xs,_,path,after,rfl,silent,last⟩ := (execution ready slots xi init).execution
    rw [silent] at path
    refine ⟨hs,value ▸ result_range body _,m,after,xs.length,init,?_,?_⟩
    · rw [quiet,← value]; exact path
    · rw [← cells]; exact last

/-- Which clauses can be recovered from this observation alone? Precisely
the ones that agree on any two behaviors with the same projection. -/
theorem expressible_iff (q : (TableRun lit → Prop) → Prop) :
    (∃ check : View lit → Prop, ∀ runs, q runs ↔ check (project runs)) ↔
    ∀ a b, project a = project b → (q a ↔ q b) := by
  constructor
  · rintro ⟨check,h⟩ a b eq
    rw [h a,h b,eq]
  · intro same
    refine ⟨fun v => ∃ r, project r = v ∧ q r,fun r => ⟨fun ok => ⟨r,rfl,ok⟩,?_⟩⟩
    rintro ⟨other,eq,ok⟩
    exact (same other r eq).mp ok

/-- Equality of projected behaviors transports even existential and
relational extensions. No assumption of downward closure is needed. -/
theorem transport (ready : Admitted body need) (slots : Nat) (xi : ExternalCalls)
    (c : TableContract lit) (valid : ∀ s, c.requires () s → Valid lit s)
    (h : Holds c writes (runs body (c.requires ()))
      (body.time Write.assignment Observe.expression) (body.cells Write.assignment Observe.expression))
    (q : View lit → Prop) (wanted : (fun r => q (project r)) ∈ c.extensions) :
    q (observed ready slots xi (c.requires ())) := by
  rw [exact_view ready slots xi _ valid]
  exact h.extensions _ wanted

end LeanC.Native.ContractView

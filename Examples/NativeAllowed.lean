import Examples.NativeGrowth

namespace Examples.NativeAllowed
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeVolatile (ctx rules Ready Observation flagEvent dataEvent outEvent)
open Examples.NativeArguments (linkedEnv)
open Examples.NativeBinary (calculation lhs rhs left_result right_result)
open Examples.NativeLimits (domain)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (event trace Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A client can select an arbitrary predicate on observable events.
The resource author supplies no numeric projection or comparison. -/
structure Allowed where
  permits : event → Prop

instance : CResourceType Allowed where isResourceType := True
instance : CResource Allowed where
  zero := ⟨fun _ => False⟩
  seqCombine a b := ⟨fun ev => a.permits ev ∨ b.permits ev⟩
  branchCombine a b := ⟨fun ev => a.permits ev ∨ b.permits ev⟩

def allowed : Law Allowed where
  holds a _ _ xs _ := ∀ ev ∈ (show List event from events xs), a.permits ev
  seq a b _ := by
    intro s xs mid ys t one two ev member
    rw [events_append,Eapp] at member
    exact (List.mem_append.mp member).imp (one ev) (two ev)
  branch a b _ := by
    intro s xs t either ev member
    exact either.imp (fun left => left ev member) (fun right => right ev member)

def ports : Allowed := ⟨fun ev =>
  (∃ x, InRange .u32 x ∧ ev = flagEvent x) ∨
  (∃ y, InRange .u32 y ∧ ev = dataEvent y) ∨
  (∃ z, InRange .s32 z ∧ ev = outEvent z)⟩

theorem sample {tr : trace} {z : Int} (obs : Observation tr z) :
    ∀ ev ∈ (show List event from tr), ports.permits ev := by
  have fits := obs.range
  obtain ⟨first,inputs,rfl⟩ := obs
  intro ev member
  cases inputs with
  | off x hx _ =>
    change ev ∈ [flagEvent x,outEvent (-1)] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl
    · exact .inl ⟨_,hx,rfl⟩
    · exact .inr (.inr ⟨_,fits,rfl⟩)
  | on x y hx _ hy =>
    change ev ∈ [flagEvent x,dataEvent y,outEvent (convertInt .s32 y)] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl
    · exact .inl ⟨_,hx,rfl⟩
    · exact .inr (.inl ⟨_,hy,rfl⟩)
    · exact .inr (.inr ⟨_,fits,rfl⟩)

instance (op : RingOp) : HistoryLaw (calculation op).evidence allowed ports where
  sound _ _ evidence := by
    obtain ⟨_,_,_,_,_,_,_,_,_,_,_,out,_,_⟩ := evidence
    obtain ⟨_,_,_,_,_,_,_,_,left,right,_,_,tr,_⟩ := out
    obtain ⟨_,_,a,_⟩ := left_result left
    obtain ⟨_,_,_,_,_,b,c,rfl,_⟩ := right_result right
    intro ev member
    rw [tr,Eapp,Eapp] at member
    rcases List.mem_append.mp member with first | more
    · exact sample a ev first
    exact (List.mem_append.mp more).elim (sample b ev) (sample c ev)

def restricted (op : RingOp) := (calculation op).withResource allowed ports

def publish (op : RingOp) := (restricted op).deliver domain
  Examples.NativeLimits.inhabited (Examples.NativeLimits.covers op)

/-- The caller can choose an arbitrary predicate that permits all
events in the derived set. Inclusion is proved once for all runs. -/
def publishWithin (op : RingOp) (policy : Allowed)
    (includes : ∀ ev, ports.permits ev → policy.permits ev) :=
  (restricted op).deliverBy domain ⟨fun _ => 55⟩ ⟨⟨fun _ => 3⟩,⟨fun _ => 0⟩⟩
    (.cons policy (ctx 9).store) Examples.NativeLimits.inhabited (Examples.NativeLimits.covers op)
    (fun _ _ _ _ h => ⟨h.1,h.2.1,fun ev member => includes ev (h.2.2.1 ev member),h.2.2.2⟩)

theorem flag_required (policy : Allowed) (denied : ¬policy.permits (flagEvent 0)) :
    ¬(∀ ev, ports.permits ev → policy.permits ev) :=
  fun includes => denied (includes _ (.inl ⟨0,by decide,rfl⟩))

example : True := by
  fail_if_success have _ := (inferInstance : Rules.Check (.cons allowed rules))
  trivial

theorem exact_code (op : RingOp) :
    (publish op).val = (Examples.NativeLimits.deliver op).val := rfl

theorem run (op : RingOp) {m : mem} (init : Ready linkedEnv empty_env m)
    (xi : ExternalCalls) (caller : function) (k : cont) (le : temp_env) :
    let start := state.State caller (publish op).val k empty_env le m
    Total xi linkedEnv start fun xs last =>
      (∃ le' after, last = .State caller .Sskip k empty_env le' after ∧
        (BinaryInteger.ring (k := .u32) op rfl).Result lhs rhs (tempId 14) () le m
          (events xs) le' after) ∧
      Budget start xs last 55 3 0 ∧ (events xs).length ≤ 9 ∧
      ∀ ev ∈ (show List event from events xs), ports.permits ev := by
  apply ((publish op).property.2.2.2.2 () xi linkedEnv caller k empty_env le m ⟨rfl,rfl,init⟩).weaken
  exact fun _ _ h => ⟨h.1,h.2.1,h.2.2.2.1,h.2.2.1⟩

end Examples.NativeAllowed

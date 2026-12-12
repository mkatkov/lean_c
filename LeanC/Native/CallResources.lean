import LeanC.Native.ExternalCall

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend.Ctypes (type)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 E0_right)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev ReturnPost := trace → val → mem → Prop

variable {Rs : List Type} {rules : Rules Rs} {tick bound : RStore Rs}
    {size : Nat} {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {fd : fundef} {vs : List val} {P : ReturnPost}

/-- One environment cannot resolve a symbol to two different callees
or two incompatible prototypes, even when the symbol is external. -/
theorem Resolves.unique {id : ident} {fd' : fundef} {args args' : List type} {ret ret' : type}
    (a : Resolves ge e id fd args ret) (b : Resolves ge e id fd' args' ret') :
    fd = fd' ∧ args = args' ∧ ret = ret' := by
  obtain ⟨ta,_,_,sa,fa⟩ := a
  obtain ⟨tb,_,_,sb,fb⟩ := b
  cases Option.some.inj (sa.symm.trans sb)
  cases Option.some.inj (fa.symm.trans fb)
  cases ta.symm.trans tb
  exact ⟨rfl,rfl,rfl⟩

/-- A callee must prove progress, termination, result, effects and costs
from the actual Callstate up to the matching Returnstate. -/
def Returns (rules : Rules Rs) (cost : RStore Rs) (size : Nat) (xi : ExternalCalls)
    (ge : genv) (fd : fundef) (vs : List val) (m : mem) (post : ReturnPost) :=
  ∀ k, call_cont k = k →
    rules.Guarantees cost size xi ge (.Callstate fd vs k m) fun xs last =>
      ∃ v after, last = .Returnstate v k after ∧ post (events xs) v after

def invocationCost (rules : Rules Rs) (tick body : RStore Rs) :=
  rules.seq tick (rules.seq body tick)

/-- Include argument evaluation, dispatch and resumption. Callee execution
can change memory, emit events and have input-dependent cost. -/
theorem Executes.call {id : ident} {dst : Option ident} {tys : List type} {ret : type}
    {args : List expr} {Q : Post}
    (unit : Tick rules tick size)
    (linked : Resolves ge e id fd tys ret) (arguments : ExactArgs ge e le m args tys vs)
    (body : Returns rules bound size xi ge fd vs m P)
    (finish : ∀ tr v after, P tr v after → Q tr (set_opttemp dst v le) after) :
    Executes rules (invocationCost rules tick bound) size xi ge fn k e le m
      (callCode dst id tys ret args) Q := by
  have enter := resolved_entry linked arguments xi fn k dst
  refine .step ⟨_,_,(enter _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr mid step
  obtain ⟨rfl,rfl⟩ := (enter _ _).mp step
  apply Total.thenDo (body (.Kcall dst fn e le k) rfl)
  rintro xs _ ⟨⟨v,after,rfl,out⟩,cost⟩
  refine .step ⟨_,_,.step_returnstate _ _ _ _ _ _ _⟩ ?_
  intro tr last edge
  cases edge with
  | step_returnstate =>
    refine .done ⟨⟨_,_,rfl,?_⟩,Rules.seq_sound
      (unit (.State fn (callCode dst id tys ret args) k e le m) (.Callstate fd vs (.Kcall dst fn e le k) m) rfl)
      (Rules.seq_sound cost (unit (.Returnstate v (.Kcall dst fn e le k) after)
        (.State fn .Sskip k e (set_opttemp dst v le) after) rfl))⟩
    rw [events, events_append]
    change Q (CompCert4Lean.Common.Events.Eapp (events xs) E0) _ _
    rw [E0_right]
    exact finish _ _ _ out

variable {extras : Rules Rs} {inner outer : RStore Rs} {n : Nat}
    {a b : RStore [StepCost, Storage]}

/-- The caller may measure the input differently. Bound the callee's
three numeric projections at its own size and transport every context
obligation on the identical history. -/
theorem Returns.atSize (run : Returns (required extras) (withExtras a inner) n xi ge fd vs m P)
    (time : (a.get .head).val n ≤ (b.get .head).val size)
    (peak : (a.get (.tail .head)).peak.val n ≤ (b.get (.tail .head)).peak.val size)
    (kept : (a.get (.tail .head)).retained.val n ≤ (b.get (.tail .head)).retained.val size)
    (transfer : ∀ s xs last, extras.Holds inner n s xs last → extras.Holds outer size s xs last) :
    Returns (required extras) (withExtras b outer) size xi ge fd vs m P := by
  intro k hk
  apply Total.weaken (run k hk)
  rintro xs last ⟨out,steps,space,more⟩
  exact ⟨out,Nat.le_trans steps time,space.relax (Nat.le_refl _) peak kept,transfer _ _ _ more⟩

theorem invocation_time (a : RStore [StepCost, Storage]) (size : Nat) :
    ((invocationCost standard oneStepCosts a).get .head).val size = (a.get .head).val size + 2 := by
  cases a with | cons time rest =>
  change 1 + (time.val size + 1) = time.val size + 2
  omega

theorem invocation_space (a : RStore [StepCost, Storage]) (size : Nat) :
    let usage := (invocationCost standard oneStepCosts a).get (.tail .head)
    let inside := a.get (.tail .head)
    usage.peak.val size = max (inside.peak.val size) (inside.retained.val size) ∧
    usage.retained.val size = inside.retained.val size := by
  cases a with | cons time rest =>
  cases rest with | cons space tail =>
  change max 0 (0 + max (space.peak.val size) (space.retained.val size + 0)) = _ ∧
    0 + (space.retained.val size + 0) = _
  simp [RStore.get]

end LeanC.Native.Resource

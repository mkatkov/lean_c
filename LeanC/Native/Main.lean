import LeanC.Native.OperandResources

namespace LeanC.Native
open LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (cc_default ident)
open CompCert4Lean.Common.Events (E0 trace)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Main

/-- A parameterless function with temporaries and no local blocks. -/
def returning (ty : CompCert4Lean.Cfrontend.Ctypes.type)
    (locals : List (ident × CompCert4Lean.Cfrontend.Ctypes.type)) (body : statement) : function :=
  ⟨ty, cc_default, [], [], locals, body⟩

/-- A parameterless signed-int main with temporaries and no local blocks. -/
def functionOf (locals : List (ident × CompCert4Lean.Cfrontend.Ctypes.type)) (body : statement) : function :=
  returning (intType .s32) locals body

/-- No user-defined external or assembly responses. CompCert builtins still execute. -/
def noProviders : ExternalCalls :=
  ⟨⟨fun _ _ _ _ _ _ _ _ => False, by intros; constructor <;> intros <;> contradiction⟩,
   ⟨fun _ _ _ _ _ _ _ _ => False, by intros; constructor <;> intros <;> contradiction⟩⟩

theorem initial_unique {p : program} {s t : state} (start : initial_state p s) (other : initial_state p t) :
    s = t := by
  cases start with
  | intro _ _ _ init symbol found _ =>
    cases other with
    | intro _ _ _ init' symbol' found' _ =>
      cases Option.some.inj (init.symm.trans init')
      cases Option.some.inj (symbol.symm.trans symbol')
      cases Option.some.inj (found.symm.trans found')
      rfl

theorem begin_sequence (xi : ExternalCalls) (ge : genv) f a b k e le m tr t :
    step1 xi ge (.State f (.Ssequence a b) k e le m) tr t ↔
      tr = E0 ∧ t = .State f a (.Kseq b k) e le m := by
  constructor
  · intro h
    cases h with
    | step_seq => exact ⟨rfl,rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl,rfl⟩; exact .step_seq _ _ _ _ _ _ _

theorem resume_sequence (xi : ExternalCalls) (ge : genv) f b k e le m tr t :
    step1 xi ge (.State f .Sskip (.Kseq b k) e le m) tr t ↔
      tr = E0 ∧ t = .State f b k e le m := by
  constructor
  · intro h
    cases h with
    | step_skip_seq => exact ⟨rfl,rfl⟩
    | step_skip_call _ _ _ _ _ _ bad _ => cases bad
  · rintro ⟨rfl,rfl⟩; exact .step_skip_seq _ _ _ _ _ _

theorem enterReturning {c : cont} (ge : genv) (ty locals body) (m : mem) (xi : ExternalCalls) tr t :
    step1 xi ge (.Callstate (.Internal (returning ty locals body)) [] c m) tr t ↔ tr = E0 ∧
    t = .State (returning ty locals body) body c empty_env (create_undef_temps locals) m := by
  constructor
  · intro h
    cases h with
    | step_internal_function _ _ _ _ _ _ _ entry =>
      cases entry with
      | intro _ _ alloc bind temps =>
        cases alloc
        cases bind
        cases temps
        exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_internal_function _ _ _ _ _ _ _ (.intro _ (.nil _) (.nil _ _) (.nil _) rfl)

theorem enter {c : cont} (ge : genv) (locals body) (m : mem) (xi : ExternalCalls) tr t :
    step1 xi ge (.Callstate (.Internal (functionOf locals body)) [] c m) tr t ↔ tr = E0 ∧
    t = .State (functionOf locals body) body c empty_env (create_undef_temps locals) m :=
  enterReturning ge _ _ _ m xi tr t

theorem return_value {c : cont} {ge : genv} {le : temp_env} {m : mem} {v out : val} {a : expr}
    (fn : function) (read : ExactValue ge empty_env le m a v)
    (cast : CompCert4Lean.Cfrontend.Cop.sem_cast v (typeof a) fn.fn_return m = some out)
    (xi : ExternalCalls) tr t :
    step1 xi ge (.State fn (.Sreturn (some a)) c empty_env le m) tr t ↔
      tr = E0 ∧ t = .Returnstate out (call_cont c) m := by
  constructor
  · intro step
    cases step with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
    | step_return_1 _ _ _ _ _ _ _ _ _ evaluated converted free =>
      cases (read _).mp evaluated
      cases Option.some.inj (cast.symm.trans converted)
      change some m = some _ at free
      cases free
      exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact .step_return_1 _ _ _ _ _ _ _ _ _ ((read _).mpr rfl) cast rfl

end Main

namespace Resource

variable {xi : ExternalCalls} {ge : genv} {s last : state} {steps : Nat} {tr : trace}
    {P : History → state → Prop} {z : int}

theorem stopped (done : final_state s z) : ¬ ∃ tr t, step1 xi ge s tr t := by
  cases done
  rintro ⟨_,_,run⟩
  cases run

/-- Every real prefix can continue. Keep the observed history so the
postcondition still constrains the entire trace and resource usage. -/
theorem Total.after_prefix (all : Total xi ge s P)
    (final : ∀ xs t, P xs t → ∃ z, final_state t z)
    (run : starN (step1 xi) ge steps s tr last) :
    ∃ xs, Actual xi ge s xs last ∧ xs.length = steps ∧ events xs = tr ∧
      Total xi ge last (fun ys t => P (xs ++ ys) t) := by
  induction run generalizing P with
  | refl => exact ⟨[],rfl,rfl,rfl,all⟩
  | step n a t first mid rest endState edge _ eq ih =>
    cases all with
    | done post =>
      obtain ⟨_,stop⟩ := final _ _ post
      exact (stopped stop ⟨_,_,edge⟩).elim
    | step progress next =>
      obtain ⟨xs,actual,len,traceEq,cont⟩ :=
        ih (next _ _ edge) (fun _ _ h => final _ _ h)
      exact ⟨(first,mid)::xs, ⟨edge,actual⟩, congrArg Nat.succ len,
        by rw [events, traceEq, eq], cont⟩

theorem Total.all_returns (all : Total xi ge s P)
    (final : ∀ xs t, P xs t → ∃ z, final_state t z)
    (run : starN (step1 xi) ge steps s tr last) (done : final_state last z) :
    ∃ xs, Actual xi ge s xs last ∧ xs.length = steps ∧ events xs = tr ∧ P xs last := by
  obtain ⟨xs,actual,len,traceEq,cont⟩ := all.after_prefix final run
  cases cont with
  | step progress _ => exact (stopped done progress).elim
  | done post => exact ⟨xs,actual,len,traceEq,by simpa using post⟩

end Resource
end LeanC.Native

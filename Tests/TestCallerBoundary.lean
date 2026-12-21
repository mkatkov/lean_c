import LeanC.Native.ResourceLaw

/-! When does a total execution proof describe every actual path to a
chosen boundary? The post may stop before a larger execution does. -/
namespace TestCallerBoundary
open LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {g : genv} {s t : state} {xs : History}

/-- Compare the path with a total-correctness proof which may stop at
an intermediate boundary. Either can be a prefix of the other. -/
theorem compare_path {P : History → state → Prop}
    (total : Total xi g s P) (actual : Actual xi g s xs t) :
    (∃ ys rest u, xs = ys ++ rest ∧ P ys u ∧ Actual xi g u rest t) ∨
    (∃ rest u, P (xs ++ rest) u ∧ Actual xi g t rest u) := by
  induction xs generalizing s P with
  | nil =>
    cases (show s = t from actual)
    obtain ⟨ys,u,_,path,post⟩ := total.record.execution
    exact .inr ⟨ys,u,post,path⟩
  | cons pair xs ih =>
    obtain ⟨tr,u⟩ := pair
    cases total with
    | done post => exact .inl ⟨[],_,_,rfl,post,actual⟩
    | step _ all =>
      rcases ih (all _ _ actual.1) actual.2 with ⟨ys,rest,v,rfl,post⟩ | ⟨rest,v,post⟩
      · exact .inl ⟨(tr,u)::ys,rest,v,rfl,post⟩
      · exact .inr ⟨rest,v,post⟩

/-- Even the *set* of boundary states cannot be visited twice.
Distinct stores and results may represent the same control point. -/
def NoRevisit (xi : ExternalCalls) (g : genv) (boundary : state → Prop) : Prop :=
  ∀ ⦃s t xs⦄, boundary s → boundary t → Actual xi g s xs t → xs = []

/-- Exact criterion for using the endpoint alone, uniformly over
all starting states and postconditions. Necessity follows by stopping
immediately at an earlier visit. -/
theorem noRevisit_iff {boundary : state → Prop} :
    NoRevisit xi g boundary ↔
    ∀ ⦃s t xs⦄ {P : History → state → Prop}, Total xi g s P →
      (∀ ys u, P ys u → boundary u) → Actual xi g s xs t → boundary t → P xs t := by
  constructor
  · intro once s t xs P all stop path endAt
    rcases compare_path all path with ⟨ys,rest,u,rfl,post,tail⟩ | ⟨rest,u,post,tail⟩
    · obtain rfl := once (stop _ _ post) endAt tail
      cases (show u = t from tail)
      simpa only [List.append_nil] using post
    · obtain rfl := once endAt (stop _ _ post) tail
      cases (show t = u from tail)
      simpa only [List.append_nil] using post
  · intro transfer s t xs start finish path
    exact (transfer (P := fun ys u => ys = [] ∧ u = s) (.done ⟨rfl,rfl⟩)
      (by rintro _ _ ⟨_,rfl⟩; exact start) path finish).1

/-- A saved continuation identifies the end of a statement without
inspecting the result slots, memory, or any particular postcondition. -/
def SingleExit (xi : ExternalCalls) (f : function) (k : cont) : Prop :=
  ∀ g e, NoRevisit xi g (fun t => ∃ l m, t = .State f .Sskip k e l m)

private theorem stopped {v m f k e l m'}
    (path : Actual xi g (.Returnstate v .Kstop m) xs (.State f .Sskip k e l m')) :
    False := by
  cases xs with
  | nil => cases (show state.Returnstate .. = state.State .. from path)
  | cons pair xs => obtain ⟨_,_⟩ := pair; cases path.1

theorem SingleExit.stop {f} : SingleExit xi f .Kstop := by
  rintro g e _ _ xs ⟨l,m,rfl⟩ ⟨_,_,rfl⟩ path
  cases xs with
  | nil => rfl
  | cons pair xs =>
    obtain ⟨_,_⟩ := pair
    obtain ⟨edge,tail⟩ := path
    cases edge
    exact False.elim (stopped tail)

/-- Returning from the entry function discards any saved loops,
sequences and switches. Only the control transfer matters here. -/
theorem SingleExit.returning {f k} (a : Option expr) (entry : call_cont k = .Kstop) :
    SingleExit xi f (.Kseq (.Sreturn a) k) := by
  rintro g e _ _ xs ⟨l,m,rfl⟩ ⟨_,_,rfl⟩ path
  cases xs with
  | nil => rfl
  | cons pair xs =>
    obtain ⟨_,_⟩ := pair
    obtain ⟨edge,tail⟩ := path
    cases edge with
    | step_skip_call _ _ _ _ _ _ bad => cases bad
    | step_skip_seq =>
      cases xs with
      | nil => cases (show state.State .. = state.State .. from tail)
      | cons pair xs =>
        obtain ⟨_,_⟩ := pair
        obtain ⟨edge,rest⟩ := tail
        cases edge <;> first
          | rw [entry] at rest; exact False.elim (stopped rest)
          | simp_all

/-- With a looping continuation even a silent three-step suffix may
reach the original boundary again. -/
theorem loop_revisits (xi : ExternalCalls) (f : function) (g : genv) (e : env)
    (l : temp_env) (m : CompCert4Lean.Common.Memory.mem) :
    ¬ SingleExit xi f (.Kloop1 .Sskip .Sskip .Kstop) := by
  intro once
  let s := state.State f .Sskip (.Kloop1 .Sskip .Sskip .Kstop) e l m
  have impossible := once g e (s := s) (t := s) ⟨l,m,rfl⟩ ⟨l,m,rfl⟩
    (xs := [(_, _),(_, _),(_, _)]) ⟨.step_skip_or_continue_loop1 _ _ _ _ _ _ _ _ (.inl rfl),
      .step_skip_loop2 _ _ _ _ _ _ _,.step_loop _ _ _ _ _ _ _,rfl⟩
  cases impossible

end TestCallerBoundary

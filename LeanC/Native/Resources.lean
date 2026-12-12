import LeanC.Native.Steps
import LeanC.CostSpec

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (Z)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Each transition records its actual trace and successor. -/
abbrev History := List (trace × state)

def events : History → trace
  | [] => E0
  | (tr, _) :: tail => Eapp tr (events tail)

/-- Total correctness up to the supplied postcondition, which identifies
the boundary of the expression. Each unfinished state must make progress,
and *every* permitted transition must have a finite continuation. -/
inductive Total (xi : ExternalCalls) (ge : genv) :
    state → (History → state → Prop) → Prop where
  | done {s post} (finish : post [] s) : Total xi ge s post
  | step {s post} (progress : ∃ tr t, step1 xi ge s tr t)
      (all : ∀ tr t, step1 xi ge s tr t →
        Total xi ge t (fun xs last => post ((tr,t) :: xs) last)) : Total xi ge s post

variable {xi : ExternalCalls} {ge : genv} {s t last : state} {P Q : History → state → Prop}

/-- The recorded length, trace and result are witnessed by actual Clight steps. -/
theorem Total.execution (h : Total xi ge s P) :
    ∃ xs last, starN (step1 xi) ge xs.length s (events xs) last ∧ P xs last := by
  induction h with
  | done finish => exact ⟨[], _, .refl _, finish⟩
  | step progress _ ih =>
    obtain ⟨tr,t,step⟩ := progress
    obtain ⟨xs,last,run,post⟩ := ih tr t step
    exact ⟨(tr,t)::xs, last, .step _ _ _ _ _ _ _ step run rfl, post⟩

theorem Total.thenDo (h : Total xi ge s P)
    (next : ∀ xs mid, P xs mid → Total xi ge mid (fun ys endState => Q (xs ++ ys) endState)) :
    Total xi ge s Q := by
  induction h generalizing Q with
  | done finish => exact next [] _ finish
  | step progress _ ih =>
    refine .step progress (fun tr t run => ?_)
    exact ih tr t run (fun xs mid post => next ((tr,t)::xs) mid post)

theorem Total.weaken (h : Total xi ge s P) (implies : ∀ xs t, P xs t → Q xs t) :
    Total xi ge s Q :=
  h.thenDo (fun xs t post => .done (by simpa using implies xs t post))

abbrev Address := block × Z

def live (m : mem) (a : Address) := Mem.perm m a.1 a.2 .Cur .Nonempty

/-- Every finite set of distinct bytes newly accessible relative to entry
fits the bound. No decidable equality on memories or heap enumeration. -/
def Extra (before after : mem) (bound : Nat) : Prop :=
  ∀ bytes : List Address, bytes.Nodup →
    (∀ a ∈ bytes, live after a ∧ ¬ live before a) → bytes.length ≤ bound

theorem Extra.same (m : mem) : Extra m m 0 := by
  intro bytes unique all
  cases bytes with
  | nil => exact Nat.le_refl _
  | cons a tail =>
    have bad := all a (.head _)
    exact False.elim (bad.2 bad.1)

private theorem split_length (p : Address → Bool) (xs : List Address) :
    (xs.filter p).length + (xs.filter (fun x => !p x)).length = xs.length := by
  induction xs with
  | nil => rfl
  | cons x xs ih => cases h : p x <;> simp [h] <;> omega

theorem Extra.trans {a b c : mem} {i j : Nat} (left : Extra a b i) (right : Extra b c j) :
    Extra a c (i+j) := by
  classical
  intro bytes unique all
  let p := fun x => decide (live b x)
  rw [← split_length p bytes]
  apply Nat.add_le_add
  · apply left _ (unique.sublist List.filter_sublist)
    intro x hx
    obtain ⟨inList, here⟩ := List.mem_filter.mp hx
    exact ⟨of_decide_eq_true here, (all x inList).2⟩
  · apply right _ (unique.sublist List.filter_sublist)
    intro x hx
    obtain ⟨inList, here⟩ := List.mem_filter.mp hx
    exact ⟨(all x inList).1, by simpa [p] using here⟩

/-- Time counts Clight transitions. Space counts newly accessible bytes
at Clight state boundaries, with a separate allowance at return. -/
structure Budget (s : state) (xs : History) (t : state) (steps peak retained : Nat) : Prop where
  time : xs.length ≤ steps
  space : ∀ x ∈ xs, Extra (memoryOf s) (memoryOf x.2) peak
  exit : Extra (memoryOf s) (memoryOf t) retained

variable {xs ys : History} {n p r n' p' r' : Nat}

theorem Budget.seq (left : Budget s xs t n p r) (right : Budget t ys last n' p' r') :
    Budget s (xs ++ ys) last (n+n') (max p (r+p')) (r+r') := by
  refine ⟨by rw [List.length_append]; exact Nat.add_le_add left.time right.time,
    ?_, left.exit.trans right.exit⟩
  intro x hx bytes unique all
  rcases List.mem_append.mp hx with early | late
  · exact Nat.le_trans (left.space x early bytes unique all) (Nat.le_max_left _ _)
  · exact Nat.le_trans ((left.exit.trans (right.space x late)) bytes unique all) (Nat.le_max_right _ _)

theorem Budget.relax (h : Budget s xs t n p r) (nt : n ≤ n') (np : p ≤ p') (nr : r ≤ r') :
    Budget s xs t n' p' r' :=
  ⟨Nat.le_trans h.time nt, fun x hx bytes nodup live => Nat.le_trans (h.space x hx bytes nodup live) np,
    fun bytes nodup live => Nat.le_trans (h.exit bytes nodup live) nr⟩

/-- Postconditions can retain arbitrary observations of both halves,
including the effects, exact return value and additional resource laws. -/
theorem sequence (left : Total xi ge s (fun xs mid => P xs mid ∧ Budget s xs mid n p r))
    (right : ∀ xs mid, P xs mid → Total xi ge mid
      (fun ys last => Q (xs ++ ys) last ∧ Budget mid ys last n' p' r')) :
    Total xi ge s (fun zs last => Q zs last ∧ Budget s zs last (n+n') (max p (r+p')) (r+r')) :=
  left.thenDo fun xs mid h => (right xs mid h.1).weaken fun _ _ k => ⟨k.1, h.2.seq k.2⟩

end LeanC.Native.Resource

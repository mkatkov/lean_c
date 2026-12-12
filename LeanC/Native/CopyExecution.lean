import LeanC.Native.CopyLoop

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (memory_chunk Mptr ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Copy

variable {xi : ExternalCalls} {ge : genv} {e : env} {le : temp_env} {m : mem}
    {n old new : Nat} {s mid t : state} {src dst : block}
    {slot toId fromId : ident} {d prev : ScalarDecl} {fn : function} {k : cont}

/-- Exact silent execution which can change bytes but cannot acquire
permissions. The caller supplies the continuation after the loop. -/
def Runs (xi : ExternalCalls) (ge : genv) (n : Nat) (s t : state) :=
  Total xi ge s fun xs last => last = t ∧ events xs = E0 ∧ xs.length = n ∧ Budget s xs last n 0 0

theorem Runs.done : Runs xi ge 0 s s :=
  Total.done ⟨rfl,rfl,rfl,Nat.le_refl _,by simp,Extra.same _⟩

theorem Runs.next (move : ∀ tr last, step1 xi ge s tr last ↔ tr = E0 ∧ last = mid)
    (space : Extra (memoryOf s) (memoryOf mid) 0) (rest : Runs xi ge n mid t) :
    Runs xi ge (n+1) s t := by
  refine .step ⟨_,_,(move _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr last step
  obtain ⟨rfl,rfl⟩ := (move _ _).mp step
  apply Total.weaken rest
  rintro xs final ⟨eq,silent,len,budget⟩
  refine ⟨eq,silent,congrArg Nat.succ len,Nat.le_of_eq (congrArg Nat.succ len),?_,space.trans budget.exit⟩
  intro x hx
  rcases List.mem_cons.mp hx with rfl | later
  · exact space
  · exact space.trans (budget.space _ later)

private theorem enter (xi : ExternalCalls) (ge : genv) fn body iter k e le m tr next :
    step1 xi ge (.State fn (.Sloop body iter) k e le m) tr next ↔
      tr = E0 ∧ next = .State fn body (.Kloop1 body iter k) e le m := by
  constructor
  · intro step
    cases step with
    | step_loop => exact ⟨rfl,rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl,rfl⟩; exact .step_loop _ _ _ _ _ _ _

private theorem advance_step (xi : ExternalCalls) (ge : genv) fn body iter k e le m tr next :
    step1 xi ge (.State fn .Sskip (.Kloop1 body iter k) e le m) tr next ↔
      tr = E0 ∧ next = .State fn iter (.Kloop2 body iter k) e le m := by
  constructor
  · intro step
    cases step with
    | step_skip_or_continue_loop1 => exact ⟨rfl,rfl⟩
    | step_skip_call _ _ _ _ _ _ call _ => cases call
  · rintro ⟨rfl,rfl⟩; exact .step_skip_or_continue_loop1 _ _ _ _ _ _ _ _ (.inl rfl)

private theorem repeat_step (xi : ExternalCalls) (ge : genv) fn body iter k e le m tr next :
    step1 xi ge (.State fn .Sskip (.Kloop2 body iter k) e le m) tr next ↔
      tr = E0 ∧ next = .State fn (.Sloop body iter) k e le m := by
  constructor
  · intro step
    cases step with
    | step_skip_loop2 => exact ⟨rfl,rfl⟩
    | step_skip_call _ _ _ _ _ _ call _ => cases call
  · rintro ⟨rfl,rfl⟩; exact .step_skip_loop2 _ _ _ _ _ _ _

private theorem stop (xi : ExternalCalls) (ge : genv) fn body iter k e le m tr next :
    step1 xi ge (.State fn .Sbreak (.Kloop1 body iter k) e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip k e le m := by
  constructor
  · intro step
    cases step with
    | step_break_loop1 => exact ⟨rfl,rfl⟩
    | step_skip_or_continue_loop1 => simp_all
  · rintro ⟨rfl,rfl⟩; exact .step_break_loop1 _ _ _ _ _ _ _

/-- Count down from the common byte length. The last zero test
takes three steps and no iteration forms the address before byte 0. -/
theorem run (source : Region m src old) (dest : Region m dst new)
    (apart : src ≠ dst) (left : n ≤ old) (right : n ≤ new)
    (toPtr : PTree.get toId le = some (.Vptr dst Ptrofs.zero))
    (fromPtr : PTree.get fromId le = some (.Vptr src Ptrofs.zero))
    (a : toId ≠ slot) (b : fromId ≠ slot)
    (ge : genv) (xi : ExternalCalls) (fn : function) (k : cont) (e : env) (d prev : ScalarDecl) :
    ∃ after, Runs xi ge (6*n+3)
      (.State fn (loop slot toId fromId d prev) k e (remaining le slot n) m)
      (.State fn .Sskip k e (remaining le slot 0) after) ∧
      Region after dst new ∧ Mem.unchanged_on (Outside dst n) m after ∧
      Copied m src after dst n := by
  induction n generalizing m with
  | zero =>
    refine ⟨m,?_,dest,Mem.unchanged_on_refl _ _,fun i h => (Nat.not_lt_zero _ h).elim⟩
    apply Runs.next (enter _ _ _ _ _ _ _ _ _) (Extra.same m)
    have branch := (counter_value ge e le m slot 0).step_if rfl (by decide) xi fn
      (move slot toId fromId d prev) .Sbreak (.Kloop1 (body slot toId fromId d prev) (advance slot) k)
    simp only [Int.natCast_zero,ne_eq,not_true_eq_false,ite_false] at branch
    apply Runs.next branch (Extra.same m)
    exact Runs.next (stop _ _ _ _ _ _ _ _ _) (Extra.same m) .done
  | succ n ih =>
    obtain ⟨mid,copy,region,same,last⟩ :=
      copy_one (Volatile.symbols ge) source dest apart (i := n) left right
    obtain ⟨after,rest,kept,outside,moved⟩ := ih (source.other (outside_other same) apart) region
      (Nat.le_of_succ_le left) (Nat.le_of_succ_le right)
    refine ⟨after,?_,kept,outside_step same outside,moved.step apart source region same outside last⟩
    have fits : n+1 ≤ 18446744073709551615 := Nat.le_trans left source.fits
    have inRange : InRange .u64 ((n+1 : Nat) : Int) := by
      change 0 ≤ _ ∧ _ < 18446744073709551616
      omega
    have branch := (counter_value ge e le m slot (n+1)).step_if rfl inRange xi fn
      (move slot toId fromId d prev) .Sbreak (.Kloop1 (body slot toId fromId d prev) (advance slot) k)
    simp only [ite_eq_left (show ((n+1 : Nat) : Int) ≠ 0 by omega)] at branch
    rw [show 6*(n+1)+3 = 6*n+3+6 by omega]
    apply Runs.next (enter _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply Runs.next branch (Extra.same m)
    apply Runs.next (move_step toPtr fromPtr a b fits copy xi fn _ e d prev)
      (copy_space ((copy _ _ _).mpr ⟨rfl,rfl,rfl⟩))
    apply Runs.next (advance_step _ _ _ _ _ _ _ _ _) (Extra.same mid)
    apply Runs.next ((previous_value ge e le mid slot fits).step_set xi fn slot _) (Extra.same mid)
    apply Runs.next (repeat_step _ _ _ _ _ _ _ _ _) (Extra.same mid)
    unfold remaining
    erw [PTree.set2]
    exact rest

end Copy
end LeanC.Native.Heap

import LeanC.Native.CopyExecution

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

def choose (slot : ident) (x y : expr) : statement :=
  .Sifthenelse (.Ebinop .Olt x y (intType .s32)) (.Sset slot x) (.Sset slot y)

def code (slot toId fromId : ident) (d prev : ScalarDecl) (x y : expr) :=
  statement.Ssequence (choose slot x y) (loop slot toId fromId d prev)

variable {x y : expr}

theorem minimum (tx : typeof x = intType .u64) (ty : typeof y = intType .u64)
    (a : InRange .u64 old) (b : InRange .u64 new)
    (u : ExactValue ge e le m x (intValue .u64 old))
    (v : ExactValue ge e le m y (intValue .u64 new))
    (xi : ExternalCalls) (fn : function) (k : cont) (slot : ident) :
    Silent xi ge 2 (.State fn (choose slot x y) k e le m)
      (.State fn .Sskip k e (remaining le slot (min old new)) m) := by
  have cmp := comparison_correct ge.genv_cenv m .lessThan rfl a b
  have flag : ExactValue ge e le m (.Ebinop .Olt x y (intType .s32))
      (intValue .s32 (if decide ((old : Int) < new) then 1 else 0)) :=
    binary_exact _ u v (by rw [tx,ty]; exact cmp)
  by_cases h : old < new
  · rw [ite_eq_left (decide_eq_true (Int.ofNat_lt.mpr h))] at flag
    rw [Nat.min_eq_left (Nat.le_of_lt h)]
    exact .next (flag.step_if rfl (by decide) xi fn (.Sset slot x) (.Sset slot y) k)
      rfl (.next (u.step_set xi fn slot k) rfl (.done _))
  · have ne : ¬(old : Int) < new := by omega
    rw [ite_eq_right (by simp [ne])] at flag
    rw [Nat.min_eq_right (by omega : new ≤ old)]
    exact .next (flag.step_if rfl (by decide) xi fn (.Sset slot x) (.Sset slot y) k)
      rfl (.next (v.step_set xi fn slot k) rfl (.done _))

private theorem prepend {l : Nat} (front : Silent xi ge l s mid) (rest : Runs xi ge n mid t) :
    Runs xi ge (n+l) s t := by
  induction front with
  | done => exact rest
  | next step same _ ih =>
    apply Runs.next step _ (ih rest)
    rw [same]
    exact Extra.same _

theorem full (source : Region m src old) (dest : Region m dst new)
    (apart : src ≠ dst)
    (toPtr : PTree.get toId le = some (.Vptr dst Ptrofs.zero))
    (fromPtr : PTree.get fromId le = some (.Vptr src Ptrofs.zero))
    (a : toId ≠ slot) (b : fromId ≠ slot)
    (tx : typeof x = intType .u64) (ty : typeof y = intType .u64)
    (u : ExactValue ge e le m x (intValue .u64 old))
    (v : ExactValue ge e le m y (intValue .u64 new))
    (xi : ExternalCalls) (fn : function) (k : cont) (d prev : ScalarDecl) :
    let len := min old new
    ∃ after, Runs xi ge (6*len+7)
      (.State fn (code slot toId fromId d prev x y) k e le m)
      (.State fn .Sskip k e (remaining le slot 0) after) ∧
      Region after dst new ∧ Mem.unchanged_on (Outside dst len) m after ∧
      Copied m src after dst len := by
  intro len
  let walk := loop slot toId fromId d prev
  obtain ⟨after,steps,region,same,copied⟩ := run source dest apart (Nat.min_le_left _ new)
    (Nat.min_le_right _ _) toPtr fromPtr a b ge xi fn k e d prev
  have oldFits : InRange .u64 old := by
    have := source.fits
    change 0 ≤ _ ∧ _ < 18446744073709551616
    omega
  have newFits : InRange .u64 new := by
    have := dest.fits
    change 0 ≤ _ ∧ _ < 18446744073709551616
    omega
  have enter : ∀ tr last,
      step1 xi ge (.State fn (code slot toId fromId d prev x y) k e le m) tr last ↔
        tr = E0 ∧ last = .State fn (choose slot x y) (.Kseq walk k) e le m := by
    intro tr last
    constructor
    · intro h
      cases h with
      | step_seq => exact ⟨rfl,rfl⟩
      | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all [code]
    · rintro ⟨rfl,rfl⟩; exact .step_seq _ _ _ _ _ _ _
  have resume : ∀ tr last,
      step1 xi ge (.State fn .Sskip (.Kseq walk k) e (remaining le slot len) m) tr last ↔
        tr = E0 ∧ last = .State fn walk k e (remaining le slot len) m := by
    intro tr last
    constructor
    · intro h
      cases h with
      | step_skip_seq => exact ⟨rfl,rfl⟩
      | step_skip_call _ _ _ _ _ _ call _ => cases call
    · rintro ⟨rfl,rfl⟩; exact .step_skip_seq _ _ _ _ _ _
  exact ⟨_,Runs.next enter (Extra.same m)
    (prepend (l := 2) (n := 6*len+4) (minimum tx ty oldFits newFits u v xi fn (.Kseq walk k) slot)
      (Runs.next resume (Extra.same m) steps)),region,same,copied⟩

def history : Evidence := fun size start xs last =>
  events xs = E0 ∧ ∃ old, xs.length = 6 * min old size + 7 ∧
    Budget start xs last xs.length 0 0 ∧ ∃ src dst,
      Copied (memoryOf start) src (memoryOf last) dst (min old size) ∧
      Mem.unchanged_on (Outside dst (min old size)) (memoryOf start) (memoryOf last)

def bounds := costs ⟨fun n => 6*n+7⟩ CResource.zero CResource.zero

theorem execute {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    [Supports history extras ctx.store] {after : mem}
    (steps : Runs xi ge (6 * min old new + 7)
      (.State fn (code slot toId fromId d prev x y) k e le m)
      (.State fn .Sskip k e (remaining le slot 0) after))
    (same : Mem.unchanged_on (Outside dst (min old new)) m after)
    (moved : Copied m src after dst (min old new)) :
    Executes (required extras) (withExtras bounds ctx.store) new xi ge fn k e le m
      (code slot toId fromId d prev x y)
      (fun tr ts out => tr = E0 ∧ ts = remaining le slot 0 ∧ out = after) := by
  let start := state.State fn (code slot toId fromId d prev x y) k e le m
  have base : standard.Guarantees bounds new xi ge start (fun xs t =>
      t = .State fn .Sskip k e (remaining le slot 0) after ∧ history new start xs t) := by
    apply Total.weaken steps
    rintro xs last ⟨rfl,silent,len,budget⟩
    refine ⟨⟨rfl,silent,old,len,?_,src,dst,moved,same⟩,standard_iff.mpr ?_⟩
    · rw [len]; exact budget
    · exact budget.relax (by change _ ≤ 6 * new + 7; omega) (Nat.le_refl _) (Nat.le_refl _)
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) history base (fun _ _ h => h.2))
  exact fun _ _ h => ⟨⟨_,_,h.1.1,h.1.2.1,rfl,rfl⟩,h.2⟩

end Copy
end LeanC.Native.Heap

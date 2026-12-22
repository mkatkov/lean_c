import LeanC.BoundedScan
import LeanC.Native.CopyExecution
import LeanC.Native.Main

/-!
A single Clight loop implements any bounded scan with a read-only
integer probe. The trace of source visits selects the required expression
proofs. Control transfers to the chosen statement under the loop
continuation, with the cursor at the match or the extent on exhaustion.
-/
namespace LeanC.Native.Scan
open LeanC.BoundedScan LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Heap.Copy (remaining counter counter_value Runs)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def guard (slot : ident) (extent : expr) : expr :=
  .Ebinop .Olt (counter slot) extent (intType .s32)

def advance (slot : ident) : statement :=
  .Sset slot (.Ebinop .Oadd (counter slot) (integerLiteral .u64 1) (intType .u64))

/-- The probe either branches immediately or saves its result in a distinct
temporary. Both forms use the same bounds check and cursor update. -/
def body (slot : ident) (extent probe : expr) (hit miss : statement)
    (saved : Option ident := none) : statement :=
  .Sifthenelse (guard slot extent)
    (match saved with
     | none => .Sifthenelse probe hit .Sskip
     | some dst => .Ssequence (.Sset dst probe)
         (.Sifthenelse (.Etempvar dst (typeof probe)) hit .Sskip)) miss

def loop (slot : ident) (extent probe : expr) (hit miss : statement)
    (saved : Option ident := none) : statement :=
  .Sloop (body slot extent probe hit miss saved) (advance slot)

def init (slot : ident) (extent probe : expr) (hit miss : statement)
    (saved : Option ident := none) : statement :=
  .Ssequence (.Sset slot (integerLiteral .u64 0)) (loop slot extent probe hit miss saved)

abbrev bodySaved (slot saved : ident) (extent probe : expr) (hit miss : statement) :=
  body slot extent probe hit miss (some saved)

abbrev initSaved (slot saved : ident) (extent probe : expr) (hit miss : statement) :=
  init slot extent probe hit miss (some saved)

variable {n i : Nat} {α : Type} {p : Fin n → Option α}
    {r : Option (Fin n × α)} {tr : List Nat}
    {ge : genv} {e : env} {le : temp_env} {m : mem} {slot : ident} {extent probe : expr}

def cursor : Option (Fin n × α) → Nat
  | some (j,_) => j.val
  | none => n

/-- Target transitions through selection of the exit statement.
Source work is charged separately by BoundedScan. -/
def steps (r : Option (Fin n × α)) :=
  3 + 6 * cursor r + (if r.isSome then 3 else 2)

/-- The longest path exhausts the slice. A hit in its last position
still avoids the increment and final failed extent test. -/
theorem steps_le (r : Option (Fin n × α)) : steps r ≤ 6*n+5 := by
  cases r with
  | none => change 3 + 6*n + 2 ≤ 6*n + 5; omega
  | some a => simp only [steps,cursor,Option.isSome_some,ite_true]; omega

theorem cursor_le (v : Visits p i r tr) : i ≤ cursor r := by
  have spec := v.spec.2.1
  cases r with
  | none => exact v.spec.2.2.1
  | some a => exact spec.1

theorem fits_le (fits : InRange .u64 n) (h : i ≤ n) : InRange .u64 i := by
  change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616 at fits
  change 0 ≤ (i : Int) ∧ (i : Int) < 18446744073709551616
  omega

theorem guard_value {index : expr} (fits : InRange .u64 n) (h : i ≤ n)
    (idxTy : typeof index = intType .u64)
    (idx : ExactValue ge e le m index (intValue .u64 i))
    (extTy : typeof extent = intType .u64)
    (ext : ExactValue ge e le m extent (intValue .u64 n)) :
    ExactValue ge e le m (.Ebinop .Olt index extent (intType .s32))
      (intValue .s32 (if i < n then 1 else 0)) := by
  have cmp := comparison_correct ge.genv_cenv m .lessThan rfl (fits_le fits h) fits
  have ok : ExactValue ge e le m (.Ebinop .Olt index extent (intType .s32))
      (intValue .s32 (if decide ((i : Int) < n) then 1 else 0)) :=
    binary_exact _ idx ext (by rw [idxTy,extTy]; exact cmp)
  simpa using ok

theorem next_value {index : expr} (fits : InRange .u64 n) (h : i < n)
    (idxTy : typeof index = intType .u64)
    (idx : ExactValue ge e le m index (intValue .u64 i)) :
    ExactValue ge e le m
      (.Ebinop .Oadd index (integerLiteral .u64 1) (intType .u64))
      (intValue .u64 (i+1 : Nat)) := by
  have a := fits_le fits (Nat.le_of_lt h)
  have b : InRange .u64 1 := by decide
  have ok : ringAt .sumOp .u64 i 1 = some ((i+1 : Nat) : Int) := by
    rw [ringAt,convert_preserves a,convert_preserves b]
    change some (convertInt .u64 ((i : Int)+1)) = _
    rw [← Int.natCast_succ]
    exact congrArg some (convert_preserves (fits_le fits h))
  exact binary_exact _ idx
    (integerLiteral_exact .u64 1) (by rw [idxTy]; exact ring_correct _ _ .sumOp rfl a b ok)

/-- A probe may change temporaries under an invariant. Its transition
must leave the cursor intact and expose the source payload on success.
The cost includes the branch which selects either the hit or the skip. -/
private def ProbeStep (xi : ExternalCalls) (ge : genv) (fn : function) (e : env)
    (m : mem) (slot : ident) (inspect hit : statement) (cost : Nat)
    (inv : temp_env → Prop) (record : temp_env → α → Prop)
    (l : temp_env) (i : Nat) (result : Option α) :=
  ∃ next, inv next ∧
    (∀ a, result = some a → record (remaining next slot i) a) ∧
    ∀ k d t, Runs xi ge d
      (.State fn (if result.isSome then hit else .Sskip) k e (remaining next slot i) m) t →
      Runs xi ge (d + cost) (.State fn inspect k e (remaining l slot i) m) t

private theorem walk (v : Visits p i r tr)
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (xi : ExternalCalls) (fn : function) (k : cont) (inspect hit miss : statement)
    (cost : Nat) (inv : temp_env → Prop) (record : temp_env → α → Prop) (initial : inv le)
    (ext : ∀ l, inv l → ∀ j : Nat, j ≤ n →
      ExactValue ge e (remaining l slot j) m extent (intValue .u64 n))
    (test : ∀ l, inv l → ∀ j : Fin n, j.val ∈ tr →
      ProbeStep xi ge fn e m slot inspect hit cost inv record l j.val (p j)) :
    let inner := statement.Sifthenelse (guard slot extent) inspect miss
    ∃ out, inv out ∧ Runs xi ge ((5 + cost) * (cursor r - i) + (if r.isSome then 2 + cost else 2))
      (.State fn (.Sloop inner (advance slot)) k e (remaining le slot i) m)
      (.State fn (if r.isSome then hit else miss)
        (.Kloop1 inner (advance slot) k) e (remaining out slot (cursor r)) m) ∧
      ∀ j a, r = some (j,a) → record (remaining out slot (cursor r)) a := by
  intro inner
  induction v generalizing le with
  | exhausted =>
    have flag := guard_value fits (Nat.le_refl n) rfl (counter_value _ _ _ _ _ _) extTy (ext le initial n (Nat.le_refl n))
    rw [ite_eq_right (Nat.lt_irrefl n)] at flag
    refine ⟨le,initial,?_,by simp⟩
    rw [cursor,Nat.sub_self,Nat.mul_zero,Nat.zero_add]
    apply Runs.next (Heap.Copy.enter _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply Runs.next (flag.step_if rfl (by decide) _ _ _ _ _) (Extra.same m)
    exact .done
  | hit j a yes =>
    have flag := guard_value fits (Nat.le_of_lt j.isLt) rfl (counter_value _ _ _ _ _ _) extTy (ext le initial _ (Nat.le_of_lt j.isLt))
    rw [ite_eq_left j.isLt] at flag
    obtain ⟨next,ok,held,branch⟩ := test le initial j (by simp)
    rw [yes] at branch
    refine ⟨next,ok,?_,?_⟩
    · rw [cursor,Nat.sub_self,Nat.mul_zero,Nat.zero_add]
      change Runs xi ge (2 + cost) _ _
      rw [Nat.add_comm 2 cost]
      apply Runs.next (Heap.Copy.enter _ _ _ _ _ _ _ _ _) (Extra.same m)
      apply Runs.next (flag.step_if rfl (by decide) _ _ _ _ _) (Extra.same m)
      simpa only [Nat.zero_add] using! branch (.Kloop1 inner (advance slot) k) 0 _ .done
    · rintro _ _ eq
      cases eq
      exact held _ yes
  | @advance j no out tail v ih =>
    have flag := guard_value fits (Nat.le_of_lt j.isLt) rfl (counter_value _ _ _ _ _ _) extTy (ext le initial _ (Nat.le_of_lt j.isLt))
    rw [ite_eq_left j.isLt] at flag
    obtain ⟨next,ok,_,branch⟩ := test le initial j (by simp)
    rw [no] at branch
    obtain ⟨last,held,rest,result⟩ := ih ok (fun l h t ht => test l h t (List.mem_cons_of_mem _ ht))
    refine ⟨last,held,?_,result⟩
    have lo := cursor_le v
    rw [show (5 + cost) * (cursor out - j.val) + (if out.isSome then 2 + cost else 2) =
      (5 + cost) * (cursor out - (j.val+1)) + (if out.isSome then 2 + cost else 2) + 3 + cost + 2 by
        rw [show cursor out - j.val = cursor out - (j.val+1) + 1 by omega, Nat.mul_succ]
        omega]
    apply Runs.next (Heap.Copy.enter _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply Runs.next (flag.step_if rfl (by decide) _ _ _ _ _) (Extra.same m)
    apply branch
    apply Runs.next (Heap.Copy.advance_step _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply Runs.next ((next_value fits j.isLt rfl (counter_value ge e next m slot _)).step_set xi fn slot _) (Extra.same m)
    apply Runs.next (Heap.Copy.repeat_step _ _ _ _ _ _ _ _ _) (Extra.same m)
    unfold Heap.Copy.remaining
    erw [PTree.set2]
    exact rest

private theorem startLoop {xi : ExternalCalls} {fn : function} {k : cont}
    {d : Nat} {t : state} {s : statement}
    (rest : Runs xi ge d (.State fn s k e (remaining le slot 0) m) t) :
    Runs xi ge (3 + d) (.State fn (.Ssequence (.Sset slot (integerLiteral .u64 0)) s) k e le m) t := by
  rw [Nat.add_comm]
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Runs.next ((integerLiteral_exact .u64 0).step_set xi fn slot _) (Extra.same m)
  exact Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m) rest

/-- Initialize the cursor once and advance only on unsuccessful probes.
No proof about the probe is needed at the extent or after an early hit.
The chosen statement still needs its own execution proof. -/
theorem run (v : Visits p 0 r tr)
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (probeTy : typeof probe = intType .s32)
    (ext : ∀ i : Nat, i ≤ n → ExactValue ge e (remaining le slot i) m extent (intValue .u64 n))
    (test : ∀ i : Fin n, i.val ∈ tr → ExactValue ge e (remaining le slot i.val) m probe
      (intValue .s32 (truthInt (p i).isSome)))
    (xi : ExternalCalls) (fn : function) (k : cont) (hit miss : statement) :
    Runs xi ge (steps r)
      (.State fn (init slot extent probe hit miss) k e le m)
      (.State fn (if r.isSome then hit else miss)
        (.Kloop1 (body slot extent probe hit miss) (advance slot) k)
        e (remaining le slot (cursor r)) m) := by
  have direct : ∀ l, l = le → ∀ j : Fin n, j.val ∈ tr →
      ProbeStep xi ge fn e m slot (.Sifthenelse probe hit .Sskip) hit 1
        (· = le) (fun _ (_ : α) => True) l j.val (p j) := by
    rintro _ rfl j visited
    refine ⟨_,rfl,fun _ _ => trivial,?_⟩
    intro c d t rest
    have branch := (test j visited).step_if probeTy (truthInt_range _) xi fn hit .Sskip c
    cases h : (p j).isSome <;> rw [h] at branch rest <;>
      exact Runs.next branch (Extra.same m) rest
  obtain ⟨_,rfl,rest,_⟩ := walk (le := le) v fits extTy xi fn k _ hit miss _ (· = le) _ rfl
    (by rintro _ rfl; exact ext) direct
  rw [steps,Nat.add_assoc]
  exact startLoop rest

/-- Saving a signed probe adds three transitions for the sequence,
assignment and resumption at each visited position. -/
def savedSteps (r : Option (Fin n × Int)) :=
  3 + 9 * cursor r + (if r.isSome then 6 else 2)

theorem savedSteps_le (r : Option (Fin n × Int)) : savedSteps r ≤ 9*n+5 := by
  cases r with
  | none => change 3 + 9*n + 2 ≤ 9*n + 5; omega
  | some a => simp only [savedSteps,cursor,Option.isSome_some,ite_true]; omega

/-- Saving the payload adds precisely a sequence, a set and a
resumption for each visited index, including a successful last probe. -/
theorem savedSteps_eq {p : Fin n → Option Int} {r : Option (Fin n × Int)}
    (v : Visits p 0 r tr) : savedSteps r = steps r + 3 * tr.length := by
  rw [v.count.1]
  cases r with
  | none => simp [savedSteps,steps,cursor,stop]; omega
  | some pair => simp [savedSteps,steps,cursor,stop]; omega

private theorem separate {saved : ident} (distinct : slot ≠ saved) (l : temp_env) (i : Nat) (x : Int) :
    PTree.set saved (intValue .s32 x) (remaining l slot i) =
      remaining (PTree.set saved (intValue .s32 x) l) slot i := by
  unfold Heap.Copy.remaining
  apply PTree.extensionality
  intro j
  by_cases s : j = slot
  · subst j
    erw [PTree.gso _ _ distinct,PTree.gss,PTree.gss]
  by_cases d : j = saved
  · subst j
    erw [PTree.gso _ _ s,PTree.gss,PTree.gss]
  erw [PTree.gso _ _ d,PTree.gso _ _ s,PTree.gso _ _ s,PTree.gso _ _ d]

/-- Stop at the first nonzero signed probe. The successful branch can
consume the saved value directly, with no further access to the input. -/
theorem runSaved {saved : ident} {p : Fin n → Option Int} {r : Option (Fin n × Int)}
    (v : Visits p 0 r tr) (distinct : slot ≠ saved)
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (probeTy : typeof probe = intType .s32)
    (ext : ∀ l (i : Nat), i ≤ n → ExactValue ge e (remaining l slot i) m extent (intValue .u64 n))
    (test : ∀ l (i : Fin n), i.val ∈ tr → ∃ x : Int, InRange .s32 x ∧
      (if x = 0 then none else some x) = p i ∧
      ExactValue ge e (remaining l slot i.val) m probe (intValue .s32 x))
    (xi : ExternalCalls) (fn : function) (k : cont) (hit miss : statement) :
    ∃ out, Runs xi ge (savedSteps r)
      (.State fn (initSaved slot saved extent probe hit miss) k e le m)
      (.State fn (if r.isSome then hit else miss)
        (.Kloop1 (bodySaved slot saved extent probe hit miss) (advance slot) k) e out m) ∧
      ∀ i x, r = some (i,x) → ExactValue ge e out m (.Etempvar saved (intType .s32)) (intValue .s32 x) := by
  let val := expr.Etempvar saved (intType .s32)
  let inspect := statement.Ssequence (.Sset saved probe) (.Sifthenelse val hit .Sskip)
  have store : ∀ l, True → ∀ j : Fin n, j.val ∈ tr →
      ProbeStep xi ge fn e m slot inspect hit 4 (fun _ => True)
        (fun l x => ExactValue ge e l m val (intValue .s32 x)) l j.val (p j) := by
    intro l _ j visited
    obtain ⟨x,range,result,read⟩ := test l j visited
    have held : ExactValue ge e (PTree.set saved (intValue .s32 x) (remaining l slot j.val)) m val
        (intValue .s32 x) := temp_exact _ (PTree.gss _ _ _)
    refine ⟨PTree.set saved (intValue .s32 x) l,trivial,?_,?_⟩
    · intro a eq
      rw [eq] at result
      split at result
      · contradiction
      cases result
      rw [← separate distinct]
      exact held
    · intro c d t rest
      have branch := held.step_if rfl range xi fn hit .Sskip c
      rw [← result,← separate distinct] at rest
      apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
      apply Runs.next (read.step_set xi fn saved _) (Extra.same m)
      apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
      by_cases zero : x = 0
      · rw [ite_eq_left zero] at rest
        simp only [ite_eq_right (show ¬x ≠ 0 from fun ne => ne zero)] at branch
        exact Runs.next branch (Extra.same m) rest
      · rw [ite_eq_right zero] at rest
        simp only [ite_eq_left zero] at branch
        exact Runs.next branch (Extra.same m) rest
  obtain ⟨out,_,rest,result⟩ := walk (le := le) v fits extTy xi fn k inspect hit miss _ _ _ trivial
    (fun l _ => ext l) store
  refine ⟨_,?_,result⟩
  unfold initSaved init loop bodySaved body
  rw [probeTy,savedSteps,Nat.add_assoc]
  exact startLoop rest

end LeanC.Native.Scan

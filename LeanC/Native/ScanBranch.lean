import LeanC.Native.BoundedScan

/-! A bounded scan followed by a conditional. Keep the exhausted cursor
to branch on a hit, or reset it to zero to branch on a positive hit. -/
namespace LeanC.Native
open LeanC.BoundedScan LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Heap.Copy (remaining counter counter_value Runs)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {post : Post}

/-- Join silent runs while preserving exact lengths and zero additional
storage, even if their endpoints have different memories. -/
theorem Heap.Copy.Runs.trans {s t u : state} {a b : Nat}
    (first : Runs xi ge a s t) (second : Runs xi ge b t u) :
    Runs xi ge (a+b) s u := by
  apply Total.thenDo first
  rintro xs _ ⟨rfl,quiet,len,budget⟩
  apply Total.weaken second
  rintro ys _ ⟨rfl,quiet',len',budget'⟩
  exact ⟨rfl,by rw [events_append,quiet,quiet']; rfl,
    by rw [List.length_append,len,len'],budget.seq budget'⟩

/-- Embed a silent statement proof at its own continuation in the
standard resource rules. The consumer chooses an upper time bound. -/
theorem Heap.Copy.Runs.executes {steps size : Nat} {code : statement} {time : StepCost}
    {out : temp_env} {after : mem}
    (run : Runs xi ge steps (.State fn code k e le m) (.State fn .Sskip k e out after))
    (bound : steps ≤ time.val size) (finish : post E0 out after) :
    Executes standard (costs time CResource.zero CResource.zero) size xi ge fn k e le m code post := by
  apply Total.weaken run
  rintro xs _ ⟨rfl,quiet,_,budget⟩
  exact ⟨⟨out,after,rfl,quiet ▸ finish⟩,
    standard_iff.mpr (budget.relax bound (Nat.le_refl _) (Nat.le_refl _))⟩

namespace ScanBranch

variable {n : Nat} {α : Type} {p : Fin n → Option α} {r : Option (Fin n × α)}
    {tr : List Nat} {slot : ident} {extent probe : expr} {yes no : statement}
    {budget : RStore [StepCost,Storage]}

def result : Option (Fin n × α) → Nat
  | none => 0
  | some (i,_) => i.val

def selected (r : Option (Fin n × α)) := decide (0 < result r)

def miss (slot : ident) : statement :=
  .Ssequence (.Sset slot (integerLiteral .u64 0)) .Sbreak

def code (slot : ident) (extent probe : expr) (yes no : statement) : statement :=
  .Ssequence (Scan.init slot extent probe .Sbreak (miss slot))
    (.Sifthenelse (counter slot) yes no)

/-- A hit at offset zero is distinct from exhaustion. The scan keeps
the original extent in the cursor on a miss. -/
def hitCode (slot : ident) (extent probe : expr) (yes no : statement) : statement :=
  .Ssequence (Scan.init slot extent probe .Sbreak .Sbreak)
    (.Sifthenelse (Scan.guard slot extent) yes no)

/-- A hit takes one final break transition. A miss takes three extra
transitions to reset the cursor before the break. -/
def scanTime : StepCost := ⟨fun n => 6*n+9⟩

def cost (arm : RStore [StepCost,Storage]) :=
  sequenceCost standard pureCosts (costs scanTime CResource.zero CResource.zero)
    (standard.seq pureCosts arm)

private theorem exitLoop {body iter : statement} :
    Runs xi ge 1 (.State fn .Sbreak (.Kloop1 body iter k) e le m)
      (.State fn .Sskip k e le m) := by
  refine .step ⟨_,_,.step_break_loop1 _ _ _ _ _ _ _⟩ ?_
  intro a last edge
  cases edge with
  | step_break_loop1 =>
    refine .done ⟨rfl,rfl,rfl,Nat.le_refl _,?_,Extra.same _⟩
    rintro x hx
    rw [List.mem_singleton.mp hx]
    exact Extra.same _
  | step_skip_or_continue_loop1 => simp_all

private theorem finish (r : Option (Fin n × α)) {body iter : statement} :
    Runs xi ge (if r.isSome then 1 else 4)
      (.State fn (if r.isSome then .Sbreak else miss slot)
        (.Kloop1 body iter k) e (remaining le slot (Scan.cursor r)) m)
      (.State fn .Sskip k e (remaining le slot (result r)) m) := by
  cases r with
  | some hit => exact exitLoop
  | none =>
    apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
    apply Runs.next ((integerLiteral_exact .u64 0).step_set xi fn slot _) (Extra.same m)
    apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
    unfold Heap.Copy.remaining
    erw [PTree.set2]
    exact exitLoop

/-- Both scan exits hand control to an exact Clight decision. Only
the arm selected by that decision needs a continuation proof. -/
private theorem thenIf {steps : Nat} {scan arm : statement} {guard : expr} {out : temp_env}
    (first : Runs xi ge steps
      (.State fn scan (.Kseq (.Sifthenelse guard yes no) k) e le m)
      (.State fn .Sskip (.Kseq (.Sifthenelse guard yes no) k) e out m))
    (bound : steps ≤ scanTime.val n)
    (next : Executes standard budget n xi ge fn k e out m arm post)
    (edge : ∀ a last, step1 xi ge (.State fn (.Sifthenelse guard yes no) k e out m) a last ↔
      a = E0 ∧ last = .State fn arm k e out m) :
    Executes standard (cost budget) n xi ge fn k e le m
      (.Ssequence scan (.Sifthenelse guard yes no)) post := by
  apply Executes.seq (P := fun a l w => a = E0 ∧ l = out ∧ w = m) (standard_tick n)
  · exact first.executes bound ⟨rfl,rfl,rfl⟩
  · rintro a l w ⟨ea,el,ew⟩
    subst a l w
    exact Tick.prepend (P := fun a last =>
      ∃ l w, last = state.State fn .Sskip k e l w ∧ post a l w)
      (standard_tick n) edge rfl next

theorem run (v : Visits p 0 r tr)
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (probeTy : typeof probe = intType .s32)
    (ext : ∀ i : Nat, i ≤ n → ExactValue ge e (remaining le slot i) m extent (intValue .u64 n))
    (test : ∀ i : Fin n, i.val ∈ tr → ExactValue ge e (remaining le slot i.val) m probe
      (intValue .s32 (truthInt (p i).isSome)))
    (arm : Executes standard budget n xi ge fn k e (remaining le slot (result r)) m
      (if selected r then yes else no) post) :
    Executes standard (cost budget) n xi ge fn k e le m (code slot extent probe yes no) post := by
  have first := Scan.run v fits extTy probeTy ext test xi fn
    (.Kseq (.Sifthenelse (counter slot) yes no) k) .Sbreak (miss slot)
  refine thenIf (first.trans (finish r)) ?_ arm ?_
  · have := Scan.steps_le r
    change _ ≤ 6*n+9
    split <;> omega
  · have ok : result r ≤ n := by cases r <;> simp [result]
    have edge := (counter_value ge e le m slot (result r)).step_if rfl (Scan.fits_le fits ok)
      xi fn yes no k
    simpa only [selected,decide_eq_true_eq,Nat.pos_iff_ne_zero,Int.natCast_ne_zero] using edge

theorem runHit (v : Visits p 0 r tr)
    (fits : InRange .u64 n) (extTy : typeof extent = intType .u64)
    (probeTy : typeof probe = intType .s32)
    (ext : ∀ i : Nat, i ≤ n → ExactValue ge e (remaining le slot i) m extent (intValue .u64 n))
    (test : ∀ i : Fin n, i.val ∈ tr → ExactValue ge e (remaining le slot i.val) m probe
      (intValue .s32 (truthInt (p i).isSome)))
    (arm : Executes standard budget n xi ge fn k e (remaining le slot (Scan.cursor r)) m
      (if r.isSome then yes else no) post) :
    Executes standard (cost budget) n xi ge fn k e le m (hitCode slot extent probe yes no) post := by
  have first := Scan.run v fits extTy probeTy ext test xi fn
    (.Kseq (.Sifthenelse (Scan.guard slot extent) yes no) k) .Sbreak .Sbreak
  rw [ite_self] at first
  refine thenIf (first.trans exitLoop) ?_ arm ?_
  · have := Scan.steps_le r
    change _ ≤ 6*n+9
    omega
  · have ok : Scan.cursor r ≤ n := by cases r <;> simp [Scan.cursor]
    have flag := Scan.guard_value fits ok rfl (counter_value ge e le m slot _) extTy (ext _ ok)
    have eq : (if Scan.cursor r < n then (1 : Int) else 0) = truthInt r.isSome := by
      cases r with
      | none => simp [Scan.cursor,truthInt]
      | some pair => simp [Scan.cursor,truthInt,pair.1.isLt]
    rw [eq] at flag
    have edge := flag.step_if rfl (truthInt_range _) xi fn yes no k
    cases b : r.isSome <;> rw [b] at edge <;> exact edge

end ScanBranch
end LeanC.Native

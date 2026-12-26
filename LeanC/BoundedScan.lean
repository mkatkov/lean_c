import LeanC.Loop
import LeanC.Contract

/-!
A bounded, read-only traversal can stop at its first successful probe.
The input length bounds the number of visits. Usage charges the probe
expression at each one, with a live cursor across evaluations.
-/

namespace LeanC.BoundedScan
open CExpr

variable {n : Nat} {α : Type} (probe : Fin n → Option α)

/-- The first successful probe returns its index and payload. The
decreasing quantity counts positions still available for inspection. -/
def scan (i : Nat) : Option (Fin n × α) :=
  if h : i < n then
    match probe ⟨i,h⟩ with
    | some a => some (⟨i,h⟩,a)
    | none => scan (i+1)
  else none
termination_by n - i

/-- A ghost history, never allocated by scan. There is no transition
past a hit and the exhausted case makes no probe. -/
inductive Visits : Nat → Option (Fin n × α) → List Nat → Prop where
  | exhausted : Visits n none []
  | hit (i : Fin n) (a : α) (yes : probe i = some a) : Visits i.val (some (i,a)) [i.val]
  | advance (i : Fin n) (no : probe i = none) {r tr} (tail : Visits (i.val+1) r tr) :
      Visits i.val r (i.val :: tr)

theorem progress (i : Nat) (hi : i ≤ n) : ∃ tr, Visits probe i (scan probe i) tr := by
  rw [scan]
  split
  · rename_i h
    cases e : probe ⟨i,h⟩ with
    | some a => exact ⟨_, .hit ⟨i,h⟩ a e⟩
    | none =>
      obtain ⟨tr,tail⟩ := progress (i+1) h
      exact ⟨_, .advance ⟨i,h⟩ e tail⟩
  · have : i = n := by omega
    subst i
    exact ⟨_, .exhausted⟩
termination_by n - i

def stop : Option (Fin n × α) → Nat
  | some (i,_) => i.val + 1
  | none => n

def First (fromIdx : Nat) : Option (Fin n × α) → Prop
  | none => ∀ j, fromIdx ≤ j.val → probe j = none
  | some (i,a) => fromIdx ≤ i.val ∧ probe i = some a ∧
      ∀ j, fromIdx ≤ j.val → j.val < i.val → probe j = none

variable {probe} {i : Nat} {r : Option (Fin n × α)} {tr : List Nat}

theorem Visits.spec (v : Visits probe i r tr) :
    r = scan probe i ∧ First probe i r ∧ i ≤ stop r ∧ stop r ≤ n ∧
    tr = List.range' i (stop r - i) := by
  induction v with
  | exhausted =>
    simp only [First, stop, Nat.sub_self, List.range'_zero]
    rw [scan, dite_eq_right (Nat.lt_irrefl n)]
    exact ⟨rfl,fun j h => False.elim (by omega),by omega,by omega,trivial⟩
  | hit j a yes =>
    rw [scan, dite_eq_left j.isLt]
    simp [yes, First, stop, Nat.succ_le_of_lt j.isLt]
    <;> intros <;> omega
  | @advance j no out tail _ ih =>
    obtain ⟨eq,first,lo,hi,trace⟩ := ih
    rw [scan, dite_eq_left j.isLt]
    simp only [no]
    refine ⟨eq,?_,by omega,hi,?_⟩
    · cases out with
      | none =>
        intro k hk
        by_cases same : k = j
        · exact same.symm ▸ no
        · exact first k (by omega)
      | some p =>
        obtain ⟨k,a⟩ := p
        obtain ⟨le,yes,before⟩ := first
        refine ⟨by omega,yes,?_⟩
        intro m hm lt
        by_cases same : m = j
        · exact same.symm ▸ no
        · exact before m (by omega) lt
    · rw [trace, show stop out - j.val = stop out - (j.val+1) + 1 by omega,
        List.range'_succ]

theorem complete (p : Fin n → Option α) :
    Visits p 0 (scan p 0) (List.range (stop (scan p 0))) := by
  obtain ⟨tr,v⟩ := progress p 0 (Nat.zero_le _)
  have e := v.spec.2.2.2.2
  rw [Nat.sub_zero, ← List.range_eq_range'] at e
  exact e ▸ v

theorem Visits.count (v : Visits probe 0 r tr) : tr.length = stop r ∧ tr.length ≤ n := by
  obtain ⟨_,_,_,le,e⟩ := v.spec
  simpa [e] using le

/-- Replacing a probe requires agreement only along the actual history.
An enriched result can also distinguish failures from ordinary hits. -/
theorem Visits.map {β : Type} (v : Visits probe i r tr)
    (f : α → β) (q : Fin n → Option β)
    (agree : ∀ j : Fin n, j.val ∈ tr → q j = (probe j).map f) :
    Visits q i (r.map (Prod.map id f)) tr := by
  induction v with
  | exhausted => exact .exhausted
  | hit j a yes =>
    exact .hit j (f a) ((agree j (by simp)).trans (by rw [yes]; rfl))
  | advance j no _ ih =>
    exact .advance j ((agree j (by simp)).trans (by rw [no]; rfl))
      (ih (fun k hk => agree k (List.mem_cons_of_mem _ hk)))

section Costs

variable {Γ : Type u} [CContext Γ] {β : Type} [IsCType β] (e : CExpr Γ β)

/-- Abstract cursor model. Each visit tests the bound, evaluates the
probe, decides whether to stop, and advances or returns. Initialization
costs one. Exhaustion adds a failed bound test and a return. One cursor
stays live in addition to any scratch used by the expression. Inputs,
result and proof history are excluded. These are reference model costs,
without a claim about stack use by Lean or a future lowering. -/
def iteration (n : Nat) : Usage :=
  Usage.unit.seq ((e.usage n).seq (Usage.unit.branch Usage.unit))

def visitsUsage (n : Nat) : Nat → Usage
  | 0 => Usage.exactCost 0 0
  | k+1 => (visitsUsage n k).seq (iteration e n)

def iterWork : StepCost := ⟨fun n => 1 + ((e.resource work).val n + (max 1 1 + 1))⟩
def iterCells : CellCost := e.resource scratch

def scanWork : StepCost :=
  CResource.seqCombine ⟨fun _ => 3⟩ (forNDiagTime (fun _ => iterWork e))

def scanCells : CellCost :=
  ⟨fun n => 1 + (forNDiagMem (fun _ => iterCells e)).val n⟩

theorem visits_fit (n k cap : Nat) (h : k ≤ cap) :
    (visitsUsage e n k).Fits (forNTimeAux cap (fun _ => iterWork e) n)
      (forNMemAux cap (fun _ => iterCells e) n) := by
  induction k generalizing cap with
  | zero => exact (Usage.exact_fits 0 0).relax (Nat.zero_le _) (Nat.zero_le _)
  | succ k ih =>
    cases cap with
    | zero => omega
    | succ cap =>
      have one := Usage.exact_fits 1 0
      have fit := one.seq ((e.resource_fits n).seq (one.branch one))
      simp only [Nat.zero_max,Nat.max_zero] at fit
      exact (ih cap (by omega)).seq fit

variable {n : Nat} {α : Type} {p : Fin n → Option α}
    {r : Option (Fin n × α)} {tr : List Nat}

def scanUsage (r : Option (Fin n × α)) (tr : List Nat) : Usage :=
  fun t m => ∃ a b, visitsUsage e n tr.length a b ∧
    t = (if r.isSome then 1 else 3) + a ∧ m = 1 + b

/-- Uniform over all probes. For a given trace this prices exactly one
evaluation of e per visited position, including its nested calls. Linking
the meaning of e to the probe is a separate semantic obligation. -/
theorem scan_fits_of_length (bound : tr.length ≤ n) :
    (scanUsage e r tr).Fits ((scanWork e).val n) ((scanCells e).val n) := by
  have fit := visits_fit e n tr.length n bound
  obtain ⟨a,b,path⟩ := fit.1
  refine ⟨⟨_,_,a,b,path,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨x,y,run,rfl,rfl⟩
  exact ⟨Nat.add_le_add (by split <;> decide : (if r.isSome then 1 else 3) ≤ 3) (fit.2 run).1,
    Nat.add_le_add_left (fit.2 run).2 _⟩

theorem scan_fits (v : Visits p 0 r tr) :
    (scanUsage e r tr).Fits ((scanWork e).val n) ((scanCells e).val n) :=
  scan_fits_of_length e v.count.2

end Costs

/-- A premise required by a probe need only hold on the prefix that
actually executes. The invariant is propagated only across continuations. -/
theorem Visits.invariant (v : Visits probe i r tr) (P : Nat → Prop)
    (initial : P i) (advance : ∀ j : Fin n, P j.val → probe j = none → P (j.val+1)) :
    ∀ j : Fin n, j.val ∈ tr → P j.val := by
  induction v with
  | exhausted => simp
  | hit j a yes =>
    intro k hk
    rw [List.mem_singleton.mp hk]
    exact initial
  | advance j no _ ih =>
    intro k hk
    rcases List.mem_cons.mp hk with eq | tail
    · exact eq.symm ▸ initial
    · exact ih (advance j initial no) k tail

section Resources
variable {scope : List Type} {β : Type} [IsCType β] (e : CExpr (ScopedDraft scope) β)
    {R : Type} [CResourceType R] [CResource R]

open CResource (seqCombine branchCombine)

/-- Extension prices for abstract cursor operations. Initialization and
advancement write the private cursor. Each guard compares it against
the extent, and the result leaves the scan with zero parameter cells.
The advance includes the addition. The standard unit cursor model
accounts for advancing as one primitive. -/
private def guard (p : SourceCharges R) := p.binary .lt CUInt64Type CUInt64Type CInt32Type
private def advance (p : SourceCharges R) :=
  seqCombine (p.binary .add CUInt64Type CUInt64Type CUInt64Type) (p.store CUInt64Type)

/-- Cost fold, with no unrolling of expressions or generated code. A
branch is essential here. The resource laws need not order a prefix
below the entire sequence. The remaining count fixes the guard outcome. -/
def remaining (p : SourceCharges R) : Nat → R
  | 0 => seqCombine (guard p) (p.returning 0)
  | k+1 => seqCombine (guard p) (seqCombine (e.operationCharges none p)
      (branchCombine (p.returning 0) (seqCombine (advance p) (remaining p k))))

def charges (len : Nat) : SourceCosts :=
  fun p => seqCombine (p.store CUInt64Type) (remaining e p len)

/-- A particular history uses the actual price of each selected probe.
The return on a hit occurs in the last visit. A miss pays for the final
failed guard, even on an empty slice. -/
def selected (law : SourceLaw R) (p : SourceCharges R) (paid : Nat → R)
    (hit : Bool) : List Nat → R
  | [] => seqCombine (guard p) (p.returning 0)
  | j :: js => seqCombine (guard p) (seqCombine (paid j) (law.selected
      (if hit && js.isEmpty then p.returning 0
       else seqCombine (advance p) (selected law p paid hit js))))

private theorem nonempty_of_hit (v : Visits probe i r tr) : (r.isSome && tr.isEmpty) = false := by
  cases v <;> simp

theorem Visits.covered (v : Visits probe i r tr) (law : SourceLaw R) (p : SourceCharges R)
    (paid : Nat → R) (actual : ∀ j ∈ tr, (operationPaths law p e none).has (paid j)) :
    law.covers (selected law p paid r.isSome tr) (remaining e p (n - i)) := by
  induction v with
  | exhausted =>
    rw [Nat.sub_self]
    exact law.refl _
  | hit j a yes =>
    rw [show n - j.val = n - (j.val+1) + 1 by omega, remaining,selected]
    exact law.seq (law.refl _) (law.seq
      ((operationPaths_fits law p).2 _ (actual _ (by simp))) (law.yes _ (law.refl _)))
  | @advance j no out tail v ih =>
    rw [show n - j.val = n - (j.val+1) + 1 by omega, remaining,selected,
      nonempty_of_hit v]
    exact law.seq (law.refl _) (law.seq
      ((operationPaths_fits law p).2 _ (actual _ (by simp)))
      (law.no _ (law.seq (law.refl _) (ih (fun k hk => actual k (List.mem_cons_of_mem _ hk))))))

/-- Resource admission only. Each length has its own extension fold.
The standard costs are functions of input length, including any calls
inside the probe. An empty input never needs a standalone probe. -/
structure Admitted (ctx : ScopedDraft scope) (e : CExpr (ScopedDraft scope) β)
    (len : Nat) : Prop where
  body : 0 < len → ResourceProof ctx e
  accepted : ctx.requiresCost (scanWork e) (scanCells e)
  additional : ctx.requiresResources (charges e len)

variable {e} {ctx : ScopedDraft scope} {limit : R} {prices : SourceCharges R} {law : SourceLaw R}

theorem Admitted.limiting_iff :
    Admitted (ctx.limiting prices law limit) e n ↔
      Admitted ctx e n ∧
      (0 < n → law.covers (e.operationCharges none prices) limit) ∧
      law.covers (charges e n prices) limit := by
  constructor
  · intro h
    exact ⟨⟨fun pos => (ResourceProof.limiting_iff _ _).mp (h.body pos) |>.1,
      h.accepted,h.additional.1⟩,fun pos => (h.body pos).additional.2,h.additional.2⟩
  · rintro ⟨h,body,all⟩
    exact ⟨fun pos => (ResourceProof.limiting_iff _ _).mpr ⟨h.body pos,body pos⟩,
      h.accepted,h.additional,all⟩

theorem Admitted.paths (h : Admitted (ctx.limiting prices law limit) e n)
    (v : Visits probe 0 r tr) (paid : Nat → R)
    (actual : ∀ j ∈ tr, (operationPaths law prices e none).has (paid j)) :
    law.covers (seqCombine (prices.store CUInt64Type) (selected law prices paid r.isSome tr)) limit :=
  law.trans (law.seq (law.refl _) (v.covered e law prices paid actual)) h.additional.2

end Resources
end LeanC.BoundedScan

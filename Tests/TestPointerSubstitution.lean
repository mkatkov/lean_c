import LeanC.Native.Contract.Pointer
import Examples.SourceCallStore

/-! The value operand overwrites the selector. Two different address
computations establish its precondition under one shared contract. -/
namespace TestPointerSubstitution
open LeanC LeanC.Contracts.Pointer LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.IntegerCall LeanC.Native.Heap LeanC.Native.Heap.WriteThrough
open LeanC.Native.Resource LeanC.CExpr.ComputesScalar
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

open Examples.WriteThrough Examples.WriteThrough.Effects Examples.NativeHeap

abbrev richer (i : Data) := Heap.write (marked i) (array i) (dest i) (select i)
abbrev alternative := CExpr.ptrAdd (.var pointer) (invokeAt fn address flag.term.expr) rfl

/-- Also store the selector at the selected address. For selector 1 the
second operand now has strictly more known contents than it expects. -/
def replacement : Computes alternative before richer (.address (fun i => (dest i).val)) :=
  .shift .base (.call (cell := dest) destination (.integer flag))
    (fun _ => Int.zero_add _) (fun i => Nat.le_of_lt (dest i).isLt)

theorem strict : richer (1,3) (array (1,3)).id 1 = some 1 ∧
    marked (1,3) (array (1,3)).id 1 = none := by decide

def spec : Spec Data where
  requires i s := s = before i
  ensures i _ x t := x = (dest i).val ∧ t (array i).id 0 = some (select i)
  modifies i _ j := j ≠ (source i).val
  history r := r.history.length ≤ 2
  time _ := 23
  memory _ := 2

/-- The selector follows from ensures. The payload follows solely from
the frame because the selected source is outside the advertised writes. -/
theorem join (i : Data) (x : Nat) (t : Contents)
    (post : spec.ensures i (before i) x t)
    (outside : ∀ g j, g ≠ (array i).id ∨ ¬ spec.modifies i (before i) j →
      t g j = before i g j) :
    x = (dest i).val ∧ ∀ g j y, marked i g j = some y → t g j = some y := by
  refine ⟨post.1,?_⟩
  intro g j y known
  unfold marked before Heap.write at known
  split at known
  · rename_i h
    rw [h.1,h.2,← known]
    exact post.2
  · split at known
    · rename_i h
      exact (outside _ _ (.inr fun ne => ne h.2)).trans
        ((ite_eq_left h).trans known)
    · contradiction

theorem checks {e : CExpr (ScopedDraft Examples.WriteThrough.scope) (CPointerType element.type)}
    {state : Data → Contents}
    (ptr : Computes e before state (.address fun i => (dest i).val))
    (paid : CExpr.ResourceProof (cap 23 2) e)
    (puts : ∀ i, state i (array i).id 0 = some (select i))
    (apart : ∀ i, (source i).val ∉ ptr.destinations i)
    (count : ∀ i, (ptr.destinations i).length ≤ 2) :
    Checks (ctx := cap 23 2) spec ptr := by
  refine CContext.satisfies_expr_iff.mpr ⟨paid,⟨?_,?_,?_,?_,?_,?_,?_⟩⟩
  · intro i s h
    exact ⟨_,⟨i,rfl⟩,rfl,h.symm⟩
  · rintro _ ⟨i,rfl⟩
    rfl
  · rintro _ ⟨i,rfl⟩
    exact ⟨rfl,puts i⟩
  · rintro _ ⟨i,rfl⟩ j written eq
    exact apart i (eq ▸ written)
  · rintro _ ⟨i,rfl⟩
    exact count i
  · exact paid.accepted.2
  · simp [spec]

theorem original : Checks (ctx := cap 23 2) spec destination :=
  checks destination (by exact sourceResources) (fun _ => ite_eq_left ⟨rfl,rfl⟩)
    (fun i => by simp [destination,mark,Evaluation.destinations,zero,source]) (fun _ => by exact Nat.le_succ 1)

theorem other : Checks (ctx := cap 23 2) spec replacement := by
  apply checks replacement (by exact sourceResources)
  · intro i
    simp [richer,marked,Heap.write,zero]
  · intro i
    simp [replacement,destination,mark,Evaluation.destinations,zero,source,dest]
  · intro i
    exact Nat.le_refl _

abbrev replaced := invokeAt fn alternative argument

/-- Both pointers fit the same budget. The enclosing expression has a
different threshold and the source rule has to check it again. -/
theorem changed_budget :
    tree.Admitted (cap 35 2) ∧ ¬ CExpr.ResourceProof (cap 35 2) replaced := by
  refine ⟨(limits 35 2).mpr (by decide),fun paid => ?_⟩
  exact (by decide : ¬ 46 ≤ 35) (paid.accepted.2 0).1

open Examples.CopyIndex (countLaw)

abbrev post (out : Data → Contents) (i : Data) :=
  Heap.write (out i) (array i) (dest i) (payload i)

theorem substituted :
    ∃ out, ∃ call : Computes replaced before (post out) (.number payload),
      call.Admitted (cap 46 2) ∧ More changed out ∧
      ∀ i, call.destinations i = [0,i.1.val,0,i.1.val] := by
  have ready := replacement.prepare (cap 23 2) admitted.rootReady admitted.valid
  exact substitute (ctx := cap 46 2) dest overwrite join replacement ready other
    (by exact sourceResources) trivial

abbrev measure (_ : Data) := 3

theorem execution :
    ∃ out, ∃ call : Computes replaced before (post out) (.number payload),
    ∃ h : call.Admitted (cap 46 2),
      (∀ work cells, call.Admitted (cap work cells) ↔ 46 ≤ work ∧ 2 ≤ cells) ∧
      (∀ limit, call.Admitted ((cap 46 2).limiting (prices fn Computed.observations)
        countLaw ⟨limit⟩) ↔ 16 ≤ limit) ∧
      (∀ i, call.destinations i = [0,i.1.val,0,i.1.val]) ∧
      directCalls (h.deliver .nil measure).val = some (List.replicate 4 h.symbol) ∧
      ∀ i, let ids := h.blocks i
           let g := globalenv h.image
           ∃ le m, Initialized ids m (array i) (source i) (payload i) ∧ ∀ (xi : ExternalCalls) (f : function) (k : cont),
             let s := state.State f (h.deliver .nil measure).val k empty_env le m
             Total xi g s fun xs last =>
               (∃ l after, last = .State f .Sskip k empty_env l after ∧
                 call.Outcome ids i 0 le m l after ∧
                 Initialized ids after (array i) (zero i) (payload i) ∧
                 Initialized ids after (array i) (dest i) (payload i) ∧
                 Initialized ids after (array i) (source i) (payload i)) ∧
               events xs = E0 ∧ Budget s xs last call.budget.1 call.budget.2 0 := by
  obtain ⟨out,call,h,more,logs⟩ := substituted
  have count : call.calls = 4 := (call.destination_count (0,0)).symm.trans
    (congrArg List.length (logs (0,0)))
  refine ⟨out,call,h,?_,?_,logs,?_,?_⟩
  · intro work cells
    rw [h.fits_iff,count]
    rfl
  · intro limit
    exact h.limiting_iff Computed.observations countLaw ⟨limit⟩
  · rw [← count]
    exact (h.occurrences .nil measure).2.1
  intro i ids g
  obtain ⟨le,m,entry⟩ := h.fromImage i Main.noProviders
  refine ⟨le,m,entry.2.2 _ _ (ite_eq_left ⟨rfl,rfl⟩),?_⟩
  intro xi f k s
  have start : call.entry ids i xi g empty_env le m := entry
  apply Total.weaken (h.implements .nil measure (f := f) (c := k) (ready := start))
  rintro xs last ⟨⟨l,after,done,res⟩,quiet,budget,_⟩
  have all : More final (post out) := more.write dest payload
  obtain ⟨first,second,third⟩ := final_reads i
  exact ⟨⟨l,after,done,res,res.agree _ _ (all i _ _ _ first),
    res.agree _ _ (all i _ _ _ second),res.agree _ _ (all i _ _ _ third)⟩,quiet,budget⟩

end TestPointerSubstitution

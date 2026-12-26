import LeanC.Contract.Dependent
import LeanC.Contract.Join
import Tests.TestArgumentBinding

/-! Contract-level experiment. The producer replaces a block. The
continuation receives a generation bounded by the producer result,
the original identifier and the post-state's size. Work and space are
parameters of the contracts, with no claim about an allocator's code. -/
namespace Tests.DependentArguments
open LeanC LeanC.Contracts LeanC.Native.Heap Tests.ArgumentBinding
open LeanC.Contracts.Composition (writes)

abbrev State := CHeap scalarTarget
abbrev Spec (I O : Type) := Contract I O State Nat (List Nat)
abbrev Args (x : Nat) := Fin (x+1) × Nat × Nat

def select (x i : Nat) (s : State) : Args x := (Fin.last x,i,s.nextId)

variable (wa wb : StepCost) (ma mb : CellCost)

def producer : Spec Nat Nat where
  requires i s := i = original.id ∧ s = heap
  ensures _ _ x m := x = replacement.id ∧ m = replaced
  modifies _ _ j := j ∈ [original.id,replacement.id]
  history r := r.history = [original.id,replacement.id]
  time := wa.val
  memory := ma.val

def consumer (x : Nat) : Spec (Args x) (Nat × Nat) where
  requires a s := s.lookup a.1.val = some request ∧ a.2.2 = s.nextId
  ensures a s r t := r = (a.2.1,a.1.val) ∧ t = s
  modifies _ _ _ := False
  history r := r.history = []
  time := wb.val
  memory := mb.val

theorem first :
    Holds (producer wa ma) writes ((producer wa ma).permits writes) wa ma := by
  refine ⟨?_,fun _ h => h.1,fun _ h => h.2.1,fun _ h => h.2.2.1,
    fun _ h => h.2.2.2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,fun _ h => nomatch h⟩
  intro i s pre
  exact ⟨⟨i,s,replacement.id,replaced,[original.id,replacement.id]⟩,
    ⟨pre,⟨rfl,rfl⟩,fun _ h => h,rfl⟩,rfl,rfl⟩

theorem second (x : Nat) :
    Holds (consumer wb mb x) writes ((consumer wb mb x).permits writes) wb mb := by
  refine ⟨?_,fun _ h => h.1,fun _ h => h.2.1,fun _ h => h.2.2.1,
    fun _ h => h.2.2.2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,fun _ h => nomatch h⟩
  intro i s pre
  exact ⟨⟨i,s,(i.2.1,i.1.val),s,[]⟩,
    ⟨pre,⟨rfl,rfl⟩,fun _ h => List.not_mem_nil h,rfl⟩,rfl,rfl⟩

def runs (pick : (x : Nat) → Nat → State → Args x) :
    Behavior Nat (Nat × Nat) State (List Nat) :=
  fun r => ∃ u, ∃ v : Run (Args u.result) (Nat × Nat) State (List Nat),
    (producer wa ma).permits writes u ∧ (consumer wb mb u.result).permits writes v ∧
    v.input = pick u.result u.input u.final ∧ v.initial = u.final ∧
    r = ⟨u.input,u.initial,v.result,v.final,u.history ++ v.history⟩

def combined : Spec Nat (Nat × Nat) where
  requires := (producer wa ma).requires
  ensures i _ p t := p = (i,replacement.id) ∧ t = replaced
  modifies := (producer wa ma).modifies
  history r := r.history = [original.id,replacement.id]
  time n := wa.val n + wb.val (n+1)
  memory n := max (ma.val n) (mb.val (n+1))
  extensions := [fun rs => Determines rs id]

theorem composed : Holds (combined wa wb ma mb) writes (runs wa wb ma mb select)
    (CResource.seqCombine wa ⟨fun n => wb.val (n+1)⟩)
    (CResource.seqCombine ma ⟨fun n => mb.val (n+1)⟩) := by
  refine ((bindArguments_iff (Y := fun _ => Nat × Nat) select (first wa ma) (second wb mb)
    (combined wa wb ma mb) (runs wa wb ma mb select) (fun _ r => r) (fun _ => Iff.rfl)
    rfl ?_ (fun _ _ _ h => List.mem_append.mp h) ?_ ?_ ?_ (fun _ s => s.nextId)
    (fun _ a => a.2.2) ⟨fun n => wb.val (n+1)⟩ ⟨fun n => mb.val (n+1)⟩
    ?_ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)).mpr ?_).1
  · intro u h
    rw [h.2.1.1,h.2.1.2]
    exact ⟨replacement.live,rfl⟩
  · rintro i s x m p t ⟨rfl,rfl⟩ ⟨rfl,rfl⟩
    exact ⟨rfl,rfl⟩
  · exact fun _ _ _ _ _ _ h => h.elim id False.elim
  · intro u v hu hv _ _
    change u.history ++ v.history = _
    rw [show u.history = _ from hu,show v.history = [] from hv,List.append_nil]
  · intro u h
    rw [h.1.2,h.2.1.2]
    exact ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro q member
    obtain rfl := List.mem_singleton.mp member
    have exactRun : ∀ r, runs wa wb ma mb select r →
        r = ⟨original.id,heap,(original.id,replacement.id),replaced,[original.id,replacement.id]⟩ := by
      rintro _ ⟨u,v,hu,hv,i,s,rfl⟩
      rw [hv.2.1.1,hv.2.1.2,show v.history = [] from hv.2.2.2,
        show u.history = [original.id,replacement.id] from hu.2.2.2,
        i,s,hu.1.1,hu.1.2,hu.2.1.1,hu.2.1.2]
      rfl
    exact fun r t hr ht _ _ => (exactRun r hr).trans (exactRun t ht).symm

def old (x i : Nat) (s : State) : Args x :=
  (⟨original.id,Nat.zero_lt_succ x⟩,i,s.nextId)

/-- The saved generation stays numerically in range. Reusing it in place
of the new one destroys coverage despite unchanged work and space. -/
theorem stale_rejected :
    ¬ Holds (combined wa wb ma mb) writes (runs wa wb ma mb old)
      (CResource.seqCombine wa ⟨fun n => wb.val (n+1)⟩)
      (CResource.seqCombine ma ⟨fun n => mb.val (n+1)⟩) := by
  intro ok
  obtain ⟨_,⟨u,v,hu,hv,i,s,_⟩,_⟩ := ok.covers original.id heap ⟨rfl,rfl⟩
  have live : v.initial.lookup v.input.1.val = some request := hv.1.1
  rw [s,i,hu.2.1.2] at live
  change none = some request at live
  contradiction

end Tests.DependentArguments

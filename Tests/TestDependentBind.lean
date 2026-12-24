import LeanC.Contract.Dependent
import LeanC.Contract.Join

namespace Tests.DependentBind
open LeanC LeanC.Contracts

variable {I S L : Type} {wa : StepCost} {ma : CellCost}
open Composition

/-- Instantiate with the existing join and closure rule. The choice of
continuation ranges over all Int results, without a binary selector.
The proof of coverage still requires the entry and size at the post-state. -/
theorem join_pass {f : Spec I S L} {g : Int → Spec I S L}
    {u : Runs I S L} {v : Int → Runs I S L} {w : Int → StepCost} {m : Int → CellCost}
    (first : Holds f Composition.writes u wa ma)
    (second : ∀ x, Holds (g x) Composition.writes (v x) (w x) (m x))
    (next : ∀ r, f.permits Composition.writes r → (g r.result).requires r.input r.final)
    (size : I → S → Nat) (argument : Run I Int S (List L) → Nat)
    (work : StepCost) (space : CellCost)
    (uniform : ∀ r, f.permits Composition.writes r →
      (g r.result).time (argument r) ≤ work.val (size r.input r.initial) ∧
      (g r.result).memory (argument r) ≤ space.val (size r.input r.initial))
    {extra : List (Clause I Int S (List L))}
    (laws : ∀ q ∈ extra, Stable pass q ∧ q ∈ f.extensions ∧ ∀ x, q ∈ (g x).extensions) :
    Holds (combined pass f g work.val space.val extra) Composition.writes (join pass u v)
      (CResource.seqCombine wa work) (CResource.seqCombine ma space) := by
  have ok : ∀ q ∈ extra, q (join pass u v) := by
    intro q h
    obtain ⟨stable,hf,hg⟩ := laws q h
    exact stable _ _ (first.extensions q hf) (fun x => (second x).extensions q (hg x))
  refine ((bind_iff (Y := fun _ => Int) first second
    (combined pass f g work.val space.val extra) (join pass u v) (fun _ y => y)
    ?_ rfl next (fun _ _ _ h => List.mem_append.mp h) ?_ ?_ ?_ size argument work space
    uniform (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)).mpr ok).1
  · intro r
    constructor
    · rintro ⟨i,j,z,hi,hj,a,b,eq,rfl⟩
      cases Option.some.inj eq
      exact ⟨i,j,hi,hj,a,b,rfl⟩
    · rintro ⟨i,j,hi,hj,a,b,rfl⟩
      exact ⟨i,j,_,hi,hj,a,b,rfl,rfl⟩
  · exact fun _ _ _ _ _ _ h k => ⟨_,_,_,h,k,rfl⟩
  · exact fun _ _ _ _ _ h => Or.imp_right (fun k => ⟨_,_,h,k⟩)
  · exact fun i j hi hj a b => ⟨i,j,hi,hj,a,b,rfl,rfl⟩

/-- A continuation doing x steps costs constant work for fixed x.
A producer returning the input size selects the diagonal of this family. -/
theorem varying_result :
    (∀ x : Nat, BigO (fun _ => x) (fun _ => 1)) ∧
    ¬ BigO (fun n => n) (fun _ => 1) := by
  refine ⟨fun x => BigO.const_le_one _ (K := x) (fun n => Nat.le_refl _),?_⟩
  intro h
  obtain ⟨k,bound⟩ := h.uniform
  have impossible := bound (k+1)
  simp at impossible
  omega

end Tests.DependentBind

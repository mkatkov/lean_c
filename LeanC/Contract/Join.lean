import LeanC.Contract

/-! Composition at the level of completed runs. Use a continuation
selected by the left value. It starts in the actual intermediate state.
The rules cover ordered write histories and reusable scratch cells. -/
namespace LeanC.Contracts.Composition

variable {I S L : Type}
abbrev Spec (I S L : Type) := Contract I Int S L (List L)
abbrev Runs (I S L : Type) := Behavior I Int S (List L)
abbrev Op := Int → Int → Option Int

def writes (h : List L) (j : L) := j ∈ h

/-- For sequencing, return the right value. For a strict binary operator
use the same right relation for every left result, with partial op.
For a conditional, select the operand by the first result. -/
def join (op : Op) (left : Runs I S L) (right : Int → Runs I S L) : Runs I S L :=
  fun r => ∃ a b z, left a ∧ right a.result b ∧ b.input = a.input ∧ b.initial = a.final ∧
    op a.result b.result = some z ∧
    r = ⟨a.input,a.initial,z,b.final,a.history ++ b.history⟩

/-- A set of runs may have a property that a composition of two such
sets lacks. Require a closure proof for each requested extension. -/
def Stable (op : Op) (q : Clause I Int S (List L)) :=
  ∀ left right, q left → (∀ x, q (right x)) → q (join op left right)

def deterministic : Clause I Int S (List L) :=
  fun runs => ∀ a b, runs a → runs b → a.input = b.input → a.initial = b.initial → a = b

theorem deterministic_stable (op : Op) : Stable op (deterministic (I := I) (S := S) (L := L)) := by
  rintro left right hl hr _ _ ⟨a,b,z,ha,hb,bi,bs,eq,rfl⟩ ⟨c,d,w,hc,hd,di,ds,eq',rfl⟩ i s
  obtain rfl := hl _ _ ha hc i s
  obtain rfl := hr _ _ _ hb hd (bi.trans di.symm) (bs.trans ds.symm)
  cases Option.some.inj (eq.symm.trans eq')
  rfl

/-- The suffix budget includes any operator or branch cost. Only
extensions requested for the whole computation need to propagate. -/
def combined (op : Op) (a : Spec I S L) (b : Int → Spec I S L)
    (time memory : Nat → Nat) (extra : List (Clause I Int S (List L))) : Spec I S L where
  requires := a.requires
  ensures i s z t := ∃ x m y, a.ensures i s x m ∧ (b x).ensures i m y t ∧ op x y = some z
  modifies i s j := a.modifies i s j ∨ ∃ x m, a.ensures i s x m ∧ (b x).modifies i m j
  history r := ∃ u v, a.history u ∧ (b u.result).history v ∧
    v.input = u.input ∧ v.initial = u.final ∧ op u.result v.result = some r.result ∧
    r = ⟨u.input,u.initial,r.result,v.final,u.history ++ v.history⟩
  time n := a.time n + time n
  memory n := max (a.memory n) (memory n)
  extensions := extra

/-- An arithmetic or branch operation incurs the usual one unit.
For plain sequencing the continuation is constant and has no such fee. -/
def suffixWork (tick : Bool) (cost : Bool → StepCost) : StepCost :=
  if tick then CResource.branchCombine (cost true) (cost false)
  else ⟨fun n => max ((cost true).val n) ((cost false).val n)⟩

def pass : Op := fun _ y => some y

theorem compose {a : Spec I S L} {b : Bool → Spec I S L}
    {left : Runs I S L} {right : Bool → Runs I S L}
    {wa : StepCost} {ma : CellCost} {wb : Bool → StepCost} {mb : Bool → CellCost}
    (pick : Int → Bool) (op : Op) (tick : Bool)
    (_plain : tick = false → (pick = fun _ => true) ∧ op = pass)
    (first : Holds a writes left wa ma)
    (second : ∀ x, Holds (b x) writes (right x) (wb x) (mb x))
    (next : ∀ i s x m, a.requires i s → a.ensures i s x m → (b (pick x)).requires i m)
    (safe : ∀ i s x m y t, a.requires i s → a.ensures i s x m →
      (b (pick x)).ensures i m y t → ∃ z, op x y = some z)
    {extra : List (Clause I Int S (List L))}
    (laws : ∀ q ∈ extra, Stable op q ∧ q ∈ a.extensions ∧ ∀ x, q ∈ (b x).extensions) :
    Holds (combined op a (fun x => b (pick x))
      (suffixWork tick (fun x => ⟨(b x).time⟩)).val
      (fun n => max ((b true).memory n) ((b false).memory n)) extra)
      writes (join op left (fun x => right (pick x)))
      (CResource.seqCombine wa (suffixWork tick wb))
      (CResource.seqCombine ma (CResource.branchCombine (mb true) (mb false))) := by
  constructor
  · intro i s start
    obtain ⟨u,hu,rfl,rfl⟩ := first.covers _ _ start
    have post := first.ensures u hu
    obtain ⟨v,hv,vi,vs⟩ := (second (pick u.result)).covers _ _ (next _ _ _ _ start post)
    have endPost := (second (pick u.result)).ensures _ hv
    rw [vi,vs] at endPost
    obtain ⟨z,eq⟩ := safe _ _ _ _ _ _ start post endPost
    exact ⟨_,⟨u,v,z,hu,hv,vi,vs,eq,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨u,_,_,hu,_,_,_,_,rfl⟩
    exact first.allowed u hu
  · rintro _ ⟨u,v,z,hu,hv,vi,vs,eq,rfl⟩
    have post := (second (pick u.result)).ensures _ hv
    rw [vi,vs] at post
    exact ⟨_,_,_,first.ensures u hu,post,eq⟩
  · rintro _ ⟨u,v,z,hu,hv,vi,vs,eq,rfl⟩ j mem
    rcases List.mem_append.mp mem with one | two
    · exact .inl (first.modifies u hu j one)
    have allowed := (second (pick u.result)).modifies _ hv j two
    rw [vi,vs] at allowed
    exact .inr ⟨_,_,first.ensures u hu,allowed⟩
  · rintro _ ⟨u,v,z,hu,hv,vi,vs,eq,rfl⟩
    exact ⟨u,v,first.history _ hu,(second (pick u.result)).history _ hv,vi,vs,eq,rfl⟩
  · intro n
    have t := max_mono ((second true).bounds n).1 ((second false).bounds n).1
    have m := max_mono ((second true).bounds n).2 ((second false).bounds n).2
    refine ⟨Nat.add_le_add (first.bounds n).1 ?_,max_mono (first.bounds n).2 m⟩
    cases tick
    · exact t
    · exact Nat.succ_le_succ t
  · intro q required
    obtain ⟨apply,leftOK,rightOK⟩ := laws q required
    exact apply _ _ (first.extensions _ leftOK) (fun x => (second (pick x)).extensions _ (rightOK (pick x)))

end LeanC.Contracts.Composition

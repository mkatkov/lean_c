import LeanC.Native.HeapCallStore

/-! Match source writes against actual consecutive Clight states.
The ordinary Stores judgment supplies exact positions. The same states
also supply the stored values, including redundant writes. -/
namespace LeanC.Native.Heap.WriteThrough
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private def assignment : state → Bool
  | .State _ (.Sassign ..) .. => true
  | _ => false

def storePairs (xs : History) := (xs.zip xs.tail).filter (fun pair => assignment pair.1.2)

variable {ge : genv} {d : ScalarDecl} {b : block} {xs ys : History} {js : List Nat}
    {h : CHeap scalarTarget} {count : Int} {ids : Blocks}
    {ref : CDynamicMemoryBlock h ⟨d,count⟩}

private theorem skip_pairs {tr : trace} {s : state} (quiet : assignment s = false) (xs : History) :
    storePairs ((tr,s)::xs) = storePairs xs := by
  cases xs <;> simp [storePairs,quiet]

private theorem Stores.pairs_append (stores : Stores ge d b xs js) (ys : History) :
    storePairs (xs ++ ys) = storePairs xs ++ storePairs ys := by
  induction stores with
  | nil => rfl
  | @skip tr s xs js quiet rest ih =>
    have no : assignment s = false := by
      cases s with
      | State _ stmt => cases stmt <;> first | rfl | exact False.elim quiet
      | _ => rfl
    rw [List.cons_append,skip_pairs no,skip_pairs no,ih]
  | write loc off stored rest ih =>
    simp only [List.cons_append,storePairs,List.tail_cons,List.zip_cons_cons,
      List.filter_cons,assignment,ite_true,List.cons.injEq,true_and] at ih ⊢
    exact ih

/-- Recover a generation, cell and value at one position in the
filtered Clight history. The successor is the actual memory after the
store, not the terminal memory of the enclosing loop. -/
def AtStore (ge : genv) (ids : Blocks) (ref : CDynamicMemoryBlock h ⟨d,count⟩)
    (pair : (trace × state) × (trace × state)) (event : (Nat × Nat) × Int) : Prop :=
  ∃ cell : Fin count.toNat, ∃ fn lhs rhs k e le before after,
    event.1 = (ref.id,cell.val) ∧
    pair = ((E0,.State fn (.Sassign lhs rhs) k e le before),(E0,.State fn .Sskip k e le after)) ∧
    ExactLocation ge e le before lhs (ids ref.id) (sizeWord (offset d cell.val)) .Full ∧
    ExactValue ge e le before rhs (scalarDatum d.kind event.2) ∧
    Store ids before ref cell event.2 after ∧ Initialized ids after ref cell event.2

def Records (ge : genv) (ids : Blocks) (ref : CDynamicMemoryBlock h ⟨d,count⟩)
    (xs : History) (es : List ((Nat × Nat) × Int)) :=
  Stores ge d (ids ref.id) xs (es.map fun e => e.1.2) ∧
  (storePairs xs).length = es.length ∧
  ∀ (i : Nat) pair ev, (storePairs xs)[i]? = some pair → es[i]? = some ev → AtStore ge ids ref pair ev

variable {as bs : List ((Nat × Nat) × Int)}

theorem Records.quiet (fn stmt k e le m) (quiet : ∀ a b, stmt ≠ statement.Sassign a b) :
    Records ge ids ref [(E0,.State fn stmt k e le m)] [] := by
  refine ⟨.skip ?_ .nil,rfl,?_⟩
  · cases stmt <;> first | trivial | exact False.elim (quiet _ _ rfl)
  · intro i pair ev _ impossible
    simp at impossible

theorem Records.append (left : Records ge ids ref xs as) (right : Records ge ids ref ys bs) :
    Records ge ids ref (xs ++ ys) (as ++ bs) := by
  refine ⟨by rw [List.map_append]; exact left.1.append right.1,?_⟩
  rw [left.1.pairs_append,List.length_append,List.length_append,left.2.1,right.2.1]
  refine ⟨rfl,?_⟩
  intro i pair ev edge atEvent
  by_cases pos : i < as.length
  · rw [List.getElem?_append_left (by rwa [left.2.1])] at edge
    rw [List.getElem?_append_left pos] at atEvent
    exact left.2.2 _ _ _ edge atEvent
  · rw [List.getElem?_append_right (by rw [left.2.1]; omega),left.2.1] at edge
    rw [List.getElem?_append_right (by omega)] at atEvent
    exact right.2.2 _ _ _ edge atEvent

theorem Records.single {fn lhs rhs k e le before after} {z : Int} {cell : Fin count.toNat}
    (world : Realizes h ids before)
    (place : ExactLocation ge e le before lhs (ids ref.id) (sizeWord (offset d cell.val)) .Full)
    (arg : ExactValue ge e le before rhs (scalarDatum d.kind z))
    (stored : Store ids before ref cell z after) (init : Initialized ids after ref cell z) :
    Records ge ids ref [(E0,.State fn (.Sassign lhs rhs) k e le before),
      (E0,.State fn .Sskip k e le after)] [((ref.id,cell.val),z)] := by
  refine ⟨.write place (world.unsigned ref (Nat.le_of_lt cell.isLt)) stored (.skip trivial .nil),
    rfl,?_⟩
  intro i pair ev first second
  cases i with
  | zero =>
    cases Option.some.inj first
    cases Option.some.inj second
    exact ⟨cell,_,_,_,_,_,_,_,_,rfl,rfl,place,arg,stored,init⟩
  | succ => simp at second

/-- The same execution cannot certify a different write log. Positions
are unique by Stores, values by the load in the immediate successor. -/
theorem Records.unique (a : Records ge ids ref xs as) (b : Records ge ids ref xs bs) : as = bs := by
  have positions := a.1.unique b.1
  apply List.ext_getElem (a.2.1.symm.trans b.2.1)
  intro i h₁ h₂
  have here : i < (storePairs xs).length := by rwa [a.2.1]
  have first := a.2.2 i _ _ (List.getElem?_eq_getElem here) (List.getElem?_eq_getElem h₁)
  have second := b.2.2 i _ _ (List.getElem?_eq_getElem here) (List.getElem?_eq_getElem h₂)
  obtain ⟨j,_,_,_,_,_,_,_,_,addr,step,_,_,_,read⟩ := first
  obtain ⟨l,_,_,_,_,_,_,_,_,other,step',_,_,_,read'⟩ := second
  have eq := congrArg (fun js => js[i]?) positions
  simp only [List.getElem?_map,List.getElem?_eq_getElem h₁,List.getElem?_eq_getElem h₂,
    Option.map_some,Option.some.injEq,addr,other] at eq
  have same : j = l := Fin.ext eq
  subst l
  cases step.symm.trans step'
  exact Prod.ext (addr.trans other.symm) (read.unique read')

theorem Records.iff (a : Records ge ids ref xs as) (log : List ((Nat × Nat) × Int)) :
    Records ge ids ref xs log ↔ log = as :=
  ⟨fun other => other.unique a,fun eq => eq.symm ▸ a⟩

/-- Indexing the assignment transitions and source events by the same
finite ordinal is a bijection, even when two assignments agree in value. -/
theorem Records.positions {n : Nat} {event : Fin n → (Nat × Nat) × Int}
    (seen : Records ge ids ref xs (List.ofFn event)) :
    ∃ size : (storePairs xs).length = n, ∀ i : Fin n,
      AtStore ge ids ref ((storePairs xs)[i.val]'(by rw [size]; exact i.isLt)) (event i) := by
  have size := seen.2.1.trans List.length_ofFn
  refine ⟨size,fun i => seen.2.2 i.val _ _ (List.getElem?_eq_getElem _) ?_⟩
  rw [List.getElem?_ofFn,dite_eq_left i.isLt]

/-- A nonempty execution cannot be attributed to another generation,
even when both allocations have identical byte contents. Empty
executions contain no address evidence. -/
theorem Records.sameTarget {count' : Int} {other : CDynamicMemoryBlock h ⟨d,count'⟩}
    {m : mem} (world : Realizes h ids m) (a : Records ge ids ref xs as)
    (b : Records ge ids other xs bs) (nonempty : 0 < as.length) : ref.id = other.id := by
  have head : 0 < (storePairs xs).length := by rwa [a.2.1]
  have right : 0 < bs.length := by rwa [← b.2.1]
  have first := a.2.2 0 _ _ (List.getElem?_eq_getElem head) (List.getElem?_eq_getElem nonempty)
  have second := b.2.2 0 _ _ (List.getElem?_eq_getElem head) (List.getElem?_eq_getElem right)
  obtain ⟨_,_,_,_,_,_,_,_,_,_,step,loc,_⟩ := first
  obtain ⟨_,_,_,_,_,_,_,_,_,_,step',loc',_⟩ := second
  cases step.symm.trans step'
  have eq := (loc _ _ _).mp ((loc' _ _ _).mpr ⟨rfl,rfl,rfl⟩)
  exact world.distinct _ _ ref.id_lt_next other.id_lt_next eq.1.symm

end LeanC.Native.Heap.WriteThrough

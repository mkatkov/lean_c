import LeanC.Contract.BoundedScan
import Tests.TestLibcMemchr

/-!
Can the scan use the actual probe operands for both definedness and
pricing? Compare the pointer and integer evaluation judgments with the
reference on the same live slice. A missing operand proof, an undersized
work limit or an insufficient load allowance must block construction.
-/
namespace Tests.LibcLoop
open LeanC LeanC.Contracts LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap
open Tests.LibcBuffer Tests.LibcMemchr Tests.LibcScan

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (xs : Bytes n)

def env (c : Int) (i : Fin n) : IntegerBindings := fun j =>
  if j = 2 then some (.s32,c) else bindings i j

/-- The cursor and needle share an environment. The pointer is the
root at slot zero of the single live allocation being inspected. -/
def operands (start : Nat) (i : Fin n) (c x y : Int) :=
  ∃ j t, Pointer.EvalIn (env c i) count.toNat start path j t ∧
    read? (contents ref xs start) ref j = some x ∧ needle.Evaluates (env c i) y

theorem operands_iff (fits : start + n ≤ count.toNat) (i : Fin n)
    {c x y : Int} (ok : domain c xs) :
    operands ref xs start i c x y ↔ x = xs i ∧ y = convertInt .u8 c := by
  have pos : InRange .u64 i.val := by
    have bound := ok.2.1
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616 at bound
    change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
    omega
  have ptr : Pointer.EvalIn (env c i) count.toNat start path (start+i.val) 0 :=
    .add (.var (by omega)) (.integer (.temp _ rfl pos)) (by omega) (by omega)
  have loadAt : read? (contents ref xs start) ref (start+i.val : Nat) = some (xs i) :=
    (input ref xs fits ok.2.2 i).read
  have arg : needle.Evaluates (env c i) (convertInt .u8 c) :=
    .cast .u8 (.temp _ rfl ok.1)
  constructor
  · rintro ⟨j,t,p,xval,yval⟩
    rw [(p.unique ptr).1] at xval
    exact ⟨Option.some.inj (xval.symm.trans loadAt), Option.some.inj (yval.correct.symm.trans arg.correct)⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨_,_,ptr,loadAt,arg⟩

def body (start : Nat) : Probes n Int Unit := fun r =>
  domain r.initial xs ∧ r.final = r.initial ∧
  ∃ x y, operands ref xs start r.input r.initial x y ∧
    r.result = if compareAt .equalTo .s32 x y = 1 then some () else none

def inv (xs : Bytes n) (c : Int) (_ : Nat) := domain c xs

theorem body_iff (fits : start + n ≤ count.toNat) (r : Run (Fin n) (Option Unit) Int Unit) :
    body ref xs start r ↔ domain r.initial xs ∧ r.final = r.initial ∧
      r.result = matchByte xs r.initial r.input := by
  unfold body
  refine and_congr_right fun ok => and_congr_right fun _ => ?_
  have x : convertInt .s32 (xs r.input) = xs r.input := promotion_value (ok.2.2 r.input)
  have y : convertInt .s32 (convertInt .u8 r.initial) = convertInt .u8 r.initial :=
    promotion_value (convert_range .u8 _)
  simp only [operands_iff ref xs fits _ ok, and_assoc, exists_and_left, exists_eq_left,compareAt,x,y,
    compareValues,truthInt,matchByte]
  change (r.result = if (if decide (xs r.input = convertInt .u8 r.initial) then (1:Int) else 0) = 1
    then some () else none) ↔ _
  by_cases eq : xs r.input = convertInt .u8 r.initial <;> simp [eq]

variable {ctx : ScopedDraft slots}

theorem checked (fits : start + n ≤ count.toNat) (paid : Admitted ctx (equalByte path needle) n) :
    CContext.Satisfies ctx (traversalSpec (equalByte path needle) (inv xs) (matchByte xs)) (fun _ _ => False)
      (traversals (inv xs) (body ref xs start)) (scanWork (equalByte path needle)) (scanCells (equalByte path needle))
      (charges (equalByte path needle) n) := by
  refine (construct ?_ (fun _ _ h _ => h) paid.accepted paid.additional).2
  intro pos
  apply CContext.satisfies_expr_iff.mpr
  refine ⟨paid.body pos,?_⟩
  constructor
  · intro i c ok
    exact ⟨⟨i,c,matchByte xs c i,c,()⟩,(body_iff ref xs fits _).mpr ⟨ok,rfl,rfl⟩,rfl,rfl⟩
  · exact fun r hr => ((body_iff ref xs fits r).mp hr).1
  · intro r hr
    obtain ⟨_,same,out⟩ := (body_iff ref xs fits r).mp hr
    exact ⟨out,same⟩
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro _ h
    cases h

/-- Erase the unit payload. All observations of the typed operands
satisfy the original memchr behavior, including the precise history.
The continuation theorem prefix_reads can use this very same trace. -/
theorem reference (fits : start + n ≤ count.toNat)
    {r : Run Unit (Option (Fin n × Unit)) Int (List Nat)}
    (run : traversals (inv xs) (body ref xs start) r) :
    runs n ⟨r.initial,xs,r.result.map Prod.fst,xs,r.history⟩ ∧
    r.result.map Prod.fst = memchr xs r.initial ∧
    Visits (matchByte xs r.initial) 0 r.result r.history := by
  obtain ⟨ok,_,q,v,actual⟩ := run
  have mapped := v.map id (matchByte xs r.initial) (by
    intro j hj
    have eq := ((body_iff ref xs fits _).mp (actual j hj)).2.2
    simpa using eq.symm)
  have eq : r.result.map (Prod.map id id) = r.result := by cases r.result <;> rfl
  rw [eq] at mapped
  exact ⟨⟨ok,rfl,_,mapped,rfl⟩, congrArg (Option.map Prod.fst) mapped.spec.1, mapped⟩

end Tests.LibcLoop

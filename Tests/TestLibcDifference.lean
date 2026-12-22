import Tests.TestLibcPair

/-!
Can the same two reads justify the sign, the bounds and the early exit?
Both paths use one source heap and partial contents, so overlapping
slices agree wherever both operands read. No target imports are needed.
-/
namespace Tests.LibcDifference
open LeanC LeanC.BoundedScan LeanC.Contracts LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap
open Tests.LibcLimits Tests.LibcScan
open Examples.CopyIndex (countLaw)

/-- Keep the probe's result live in addition to the cursor. The source
branch consumes the result of one expression evaluation. The extra cell
is private scratch, independent of how the target saves that result. -/
def saving {scope : List Type} (ctx : ScopedDraft scope) :=
  ctx.requiring (fun w m => ctx.requiresCost w ⟨fun n => m.val n + 1⟩)

def Ready (ctx : Nat → ScopedDraft pairSlots) :=
  ∀ n, Admitted (saving ((ctx n).forActivation 3)) LibcLimits.difference n

def limits (n work cells cap : Nat) :=
  ((ScopedDraft.empty pairSlots).requiring (fun w m => w.val n ≤ work ∧ m.val n ≤ cells)).limiting
    loads countLaw ⟨cap⟩

def limitsAt (n : Nat) := limits n (4 + n * 12) 5 (n * 2)

theorem costs (n : Nat) :
    (scanWork LibcLimits.difference).val n = 3 + n * 12 ∧
    (scanCells LibcLimits.difference).val n = 1 := by
  have t (k : Nat) : forNTimeAux k (fun _ => iterWork LibcLimits.difference) n = k * 12 := by
    induction k with
    | zero => rfl
    | succ k ih =>
      rw [forNTimeAux,ih,Nat.succ_mul]
      rfl
  have m := forNMemAux_le (body := fun _ => iterCells LibcLimits.difference) (K := 0)
    (fun _ _ => Nat.le_refl _) n n
  exact ⟨congrArg (3 + ·) (t n),congrArg (1 + ·) (Nat.eq_zero_of_le_zero m)⟩

/-- The activation adds one return, the three parameters and a cell
for the saved difference to every possible path, including exhaustion. -/
theorem activation_fits {n : Nat} {xs ys : Bytes n} {r tr}
    (v : Visits (LibcScan.difference xs ys) 0 r tr) :
    CExpr.Usage.Fits (fun t m => ∃ a b, scanUsage LibcLimits.difference r tr a b ∧
      t = a + 1 ∧ m = b + 1 + 3) (4 + n * 12) 5 := by
  have bound := scan_fits LibcLimits.difference v
  rw [(costs n).1,(costs n).2] at bound
  obtain ⟨a,b,path⟩ := bound.1
  refine ⟨⟨_,_,a,b,path,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,run,rfl,rfl⟩
  have := bound.2 run
  omega

theorem admitted_iff (n t m cap : Nat) :
    Admitted (saving ((limits n t m cap).forActivation 3)) LibcLimits.difference n ↔
      4 + n * 12 ≤ t ∧ 5 ≤ m ∧ n * 2 ≤ cap := by
  obtain ⟨work,cells⟩ := costs n
  constructor
  · intro ok
    have a := ok.accepted.2.2.2
    change (scanWork LibcLimits.difference).val n + 1 ≤ t ∧
      (scanCells LibcLimits.difference).val n + 1 + 3 ≤ m at a
    have c : (charges LibcLimits.difference n loads).val ≤ cap := ok.additional.1.2
    rw [work,cells] at a
    rw [two_buffers] at c
    omega
  · rintro ⟨time,space,reads⟩
    have both {w : StepCost} {s : CellCost} (t' : w.val n + 1 ≤ t) (m' : s.val n + 1 + 3 ≤ m) :
        (saving ((limits n t m cap).forActivation 3)).requiresCost w s :=
      ⟨⟨⟨trivial,by omega,by omega⟩,trivial,t',by change s.val n + 3 ≤ m; omega⟩,
        ⟨trivial,by omega,by change s.val n + 1 ≤ m; omega⟩,trivial,t',m'⟩
    have extra {c : SourceCosts} (h : (c loads).val ≤ cap) :
        (saving ((limits n t m cap).forActivation 3)).requiresResources c :=
      ⟨⟨trivial,h⟩,trivial,Nat.le_trans (Nat.le_of_eq (Nat.add_zero _)) h⟩
    refine ⟨?_,both (by rw [work]; omega) (by rw [cells]; omega),extra (by rwa [two_buffers])⟩
    intro pos
    apply CExpr.ResourceProof.derive
    · exact both (show 9 + 1 ≤ t by omega) (show 0 + 1 + 3 ≤ m by omega)
    · exact extra (show 2 ≤ cap by omega)

theorem ready : Ready limitsAt :=
  fun _ => (admitted_iff ..).mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩

example : ¬ Ready (fun n => limits n (4 + n * 12) 4 (n * 2)) := by
  intro h
  have := (admitted_iff ..).mp (h 0)
  omega

example : ¬ Ready (fun n => limits n (4 + n * 12) 5 (n * 2 - 1)) := by
  intro h
  have := (admitted_iff ..).mp (h 1)
  omega

variable {n : Nat} {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨byte,count⟩} {start : Nat} {xs ys : Bytes n}

/-- A slice is a statement about existing contents. Equal addresses in
two slices cannot stand for different mathematical bytes. -/
def Slice (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (start : Nat) (xs : Bytes n) :=
  start + n ≤ count.toNat ∧ ∀ i : Fin n, w ref.id (start + i.val) = some (xs i)

theorem Slice.range (s : Slice w ref start xs) (ok : ValidContents h w) (i : Fin n) :
    InRange .u8 (xs i) :=
  ok ref ⟨start + i.val,by have := s.1; omega⟩ (s.2 i)

theorem Slice.bound (s : Slice w ref start xs) : start + n ≤ 18446744073709551615 := by
  exact extent_bound ref s.1

theorem Slice.length (s : Slice w ref start xs) : InRange .u64 n := by
  have := s.bound
  change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
  omega

def bindings (i : Fin n) : IntegerBindings := fun j => if j = 2 then some (.u64,i.val) else none

def operand (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (start : Nat) (base : Root) (i : Fin n) (x : Int) :=
  ∃ j t, Pointer.EvalIn (bindings i) count.toNat start (path base) j t ∧ read? w ref j = some x

theorem Slice.operand_iff (s : Slice w ref start xs) (base : Root) (i : Fin n) (x : Int) :
    operand w ref start base i x ↔ x = xs i := by
  have fit := s.1
  have ix : InRange .u64 i.val := by
    have := s.bound
    change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
    omega
  have addr : Pointer.EvalIn (bindings i) count.toNat start (path base) (start+i.val) 0 :=
    .add (.var (by omega)) (.integer (.temp _ rfl ix)) (by omega) (by omega)
  have load : read? w ref (start+i.val : Nat) = some (xs i) :=
    read_some.mpr ⟨⟨_,by omega⟩,rfl,s.2 i⟩
  constructor
  · rintro ⟨j,t,p,e⟩
    rw [(p.unique addr).1] at e
    exact Option.some.inj (e.symm.trans load)
  · rintro rfl
    exact ⟨_,_,addr,load⟩

theorem subtract {x y : Int} (a : InRange .u8 x) (b : InRange .u8 y) :
    ringAt .differenceOp .s32 x y = some (x-y) := by
  rw [ringAt,show convertInt .s32 x = x from promotion_value a,
    show convertInt .s32 y = y from promotion_value b]
  apply checkInt_some.mpr
  refine ⟨rfl,?_⟩
  change 0 ≤ x ∧ x < 256 at a
  change 0 ≤ y ∧ y < 256 at b
  change -2147483648 ≤ x-y ∧ x-y < 2147483648
  omega

variable {count' : Int} {other : CDynamicMemoryBlock h ⟨byte,count'⟩} {offset : Nat}

/-- Both paths evaluate at the same cursor in the same heap description. -/
def body (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (other : CDynamicMemoryBlock h ⟨byte,count'⟩) (start offset : Nat) :
    Probes n Unit Int := fun r =>
  ∃ x y z, operand w ref start ⟨0,rfl⟩ r.input x ∧ operand w other offset ⟨1,rfl⟩ r.input y ∧
    ringAt .differenceOp .s32 x y = some z ∧ r.result = if z = 0 then none else some z

theorem body_iff (ok : ValidContents h w) (a : Slice w ref start xs) (b : Slice w other offset ys)
    (r : Run (Fin n) (Option Int) Unit Unit) :
    body w ref other start offset r ↔ r.result = LibcScan.difference xs ys r.input := by
  simp [body, a.operand_iff, b.operand_iff, subtract (a.range ok r.input) (b.range ok r.input),
    LibcScan.difference]

def inv (_ : Unit) (_ : Nat) := True

theorem checked (ok : ValidContents h w) (a : Slice w ref start xs) (b : Slice w other offset ys)
    {ctx : ScopedDraft pairSlots} (paid : Admitted ctx LibcLimits.difference n) :
    CContext.Satisfies ctx
      (traversalSpec LibcLimits.difference inv (fun _ => LibcScan.difference xs ys)) (fun _ _ => False)
      (traversals inv (body w ref other start offset)) (scanWork LibcLimits.difference)
      (scanCells LibcLimits.difference) (charges LibcLimits.difference n) := by
  refine (construct ?_ (fun _ _ h _ => h) paid.accepted paid.additional).2
  intro pos
  apply CContext.satisfies_expr_iff.mpr
  refine ⟨paid.body pos,?_⟩
  constructor
  · intro i s _
    exact ⟨⟨i,s,LibcScan.difference xs ys i,s,()⟩,(body_iff ok a b _).mpr rfl,rfl,rfl⟩
  · exact fun _ _ => trivial
  · exact fun r hr => ⟨(body_iff ok a b r).mp hr,rfl⟩
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro _ h
    cases h

theorem visits (ok : ValidContents h w) (a : Slice w ref start xs) (b : Slice w other offset ys)
    {ctx : Nat → ScopedDraft pairSlots} (paid : Ready ctx) :
    ∃ r tr, Visits (LibcScan.difference xs ys) 0 r tr ∧
      (r.map Prod.snd).getD 0 = memcmp xs ys ∧ tr.length * 2 ≤ n * 2 := by
  obtain ⟨r,run,_,_⟩ := (checked ok a b (paid n)).covers () () trivial
  obtain ⟨_,_,q,v,actual⟩ := run
  have mapped := v.map id (LibcScan.difference xs ys) (by
    intro j hj
    simpa using ((body_iff ok a b _).mp (actual j hj)).symm)
  exact ⟨_,_,mapped,by rw [mapped.spec.1]; rfl,Nat.mul_le_mul_right 2 mapped.count.2⟩

end Tests.LibcDifference

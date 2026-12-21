import LeanC.Contract
import LeanC.AllocationConstruction

/-! Which clauses follow from the existing source judgments on a scalar heap?
An observation records one atomic metadata transition, including the logical
request on a refusal. It makes no claim about calls or stores in Clight. -/
namespace LeanC.Contracts.Allocation
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Heap LeanC.Contracts

abbrev State := CHeap scalarTarget
abbrev Request := CAllocationRequest ScalarDecl

structure Observation where
  request : Option Request
  installed : Option Nat
  retired : Option Nat

def writes (o : Observation) (j : Nat) := o.installed = some j ∨ o.retired = some j

/-- Additional live source cells at reservation, before any old generation
can be released. Entry storage and allocator overhead are excluded. -/
def reserved (o : Observation) :=
  match o.request, o.installed with
  | some r, some _ => r.count.toNat
  | _, _ => 0

variable {I : Type} {h t : State} {d prev : ScalarDecl} {reply : I → CAllocatorReply}
    {test count old : I → Int} {size : I → Nat} {capacity : Nat → Nat}

def previous : CAllocationAction h → Option Request
  | .fresh => none
  | @CAllocationAction.resize _ _ _ r _ => some r

def generation : CAllocationAction h → Option Nat
  | .fresh => none
  | .resize block => some block.id

def observe {action : CAllocationAction h} {req : Request} {answer : CAllocatorReply}
    (out : CAllocationResult action req answer t) : Observation :=
  ⟨some req, out.block?.map (·.id), out.block?.bind (fun _ => generation action)⟩

/-- The input contains a generation exactly for resize. Its live handle
must match the old declaration and evaluated count, even on refusal. -/
abbrev Inputs (I : Type) := I × Option Nat
abbrev Spec (I : Type) := Contract (Inputs I) (Option Nat) State Nat Observation

def runs (before : I → Option Request) (d : ScalarDecl) (count : I → Int)
    (reply : I → CAllocatorReply) : Behavior (Inputs I) (Option Nat) State Observation :=
  fun r => ∃ (i : I) (h t : State) (a : CAllocationAction h)
      (out : CAllocationResult a ⟨d,count i⟩ (reply i) t),
    previous a = before i ∧
    r = ⟨(i,generation a),h,out.block?.map (·.id),t,observe out⟩

def spec (before : I → Option Request) (test : I → Int) (d : ScalarDecl)
    (count : I → Int) (size : I → Nat) (work : StepCost) (space : CellCost) : Spec I where
  requires arg h := ∃ a : CAllocationAction h, previous a = before arg.1 ∧ generation a = arg.2
  ensures arg h z t :=
    (test arg.1 ≠ 0 ↔ ∃ id, z = some id) ∧
    (z = none → t = h) ∧
    (∀ id, z = some id → id = h.nextId ∧ t.lookup id = some ⟨d,count arg.1⟩ ∧
      (∀ j, arg.2 = some j → t.lookup j = none)) ∧
    t.liveCells + cells test (fun i => ((before i).map (·.count)).getD 0) arg.1 =
      h.liveCells + cells test count arg.1
  modifies arg h j := test arg.1 ≠ 0 ∧ (j = h.nextId ∨ arg.2 = some j)
  history r :=
    r.history.request = some ⟨d,count r.input.1⟩ ∧
    r.history.installed = r.result ∧
    r.history.retired = r.result.bind (fun _ => r.input.2) ∧
    reserved r.history = cells test count r.input.1 ∧
    reserved r.history ≤ space.val (size r.input.1) ∧
    ∀ j, ¬ writes r.history j → r.final.lookup j = r.initial.lookup j
  time := work.val
  memory := space.val

variable {scope : List Type} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {env : I → IntegerBindings} {a b : IntegerDecl}
    {x : CheckedInteger (ScopedDraft scope) env a old}
    {y : CheckedInteger (ScopedDraft scope) env b count}
    {base : CVarRef (ScopedDraft scope) (CPointerType prev.type)}

/-- One reduction for fresh requests and resizes, with the frozen guard,
the original charges, the live-cell equation and a grant bound. -/
private theorem establish {before : I → Option Request} {work : StepCost} {space : CellCost}
    {charges : SourceCosts} (decision : Decision p env test d count reply)
    (accepted : ctx.requiresCost work space) (extra : ctx.requiresResources charges)
    (fits : ∀ i, cells test count i ≤ space.val (size i))
    (live : ∀ i {h t : State} (a : CAllocationAction h)
      (_out : CAllocationResult a ⟨d,count i⟩ (reply i) t), previous a = before i →
      t.liveCells + cells test (fun i => ((before i).map (·.count)).getD 0) i =
        h.liveCells + cells test count i) :
    CContext.Satisfies ctx (spec before test d count size work space)
      writes (runs before d count reply) work space charges := by
  refine ⟨⟨?_,?_,?_,?_,?_,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,?_⟩,accepted,extra⟩
  · rintro ⟨i,j⟩ h ⟨act,req,rfl⟩
    obtain ⟨t,out⟩ := h.allocate act ⟨d,count i⟩ (reply i)
    exact ⟨_,⟨i,h,t,act,out,req,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨i,h,t,act,out,req,rfl⟩
    exact ⟨act,req,rfl⟩
  · rintro _ ⟨i,h,t,act,out,req,rfl⟩
    refine ⟨?_,?_,?_,live i act out req⟩
    · rw [decision.agrees i out]
      cases out.block? <;> simp
    · exact fun no => out.unchanged_of_no_block (Option.map_eq_none_iff.mp no)
    · intro j granted
      obtain ⟨new,got,rfl⟩ := Option.map_eq_some_iff.mp granted
      refine ⟨(out.fresh_generation got).1,new.live,?_⟩
      intro k oldId
      cases act with
      | fresh => contradiction
      | resize ref =>
        cases Option.some.inj oldId
        exact out.resize_retires_old ref got
  · rintro _ ⟨i,h,t,act,out,req,rfl⟩ j touched
    change writes (observe out) j at touched
    unfold writes observe at touched
    cases got : out.block? with
    | none => simp [got] at touched
    | some new =>
      refine ⟨(decision.agrees i out).mpr ⟨_,got⟩,?_⟩
      simp only [got,Option.map_some,Option.bind_some,Option.some.injEq] at touched
      exact touched.imp_left fun eq => eq.symm.trans (out.fresh_generation got).1
  · rintro _ ⟨i,h,t,act,out,req,rfl⟩
    have amount : reserved (observe out) = cells test count i := by
      unfold observe
      cases got : out.block? with
      | none =>
        have off : test i = 0 := by
          apply Classical.byContradiction
          intro on
          obtain ⟨_,eq⟩ := (decision.agrees i out).mp on
          rw [got] at eq
          contradiction
        rw [cells,ite_eq_left off]; rfl
      | some new => rw [cells,ite_eq_right ((decision.agrees i out).mpr ⟨_,got⟩)]; rfl
    refine ⟨rfl,rfl,?_,amount,amount ▸ fits i,?_⟩
    · unfold observe
      cases out.block? <;> rfl
    · intro j away
      change ¬ writes (observe out) j at away
      change t.lookup j = h.lookup j
      cases got : out.block? with
      | none => rw [out.unchanged_of_no_block got]
      | some new =>
        have ne : j ≠ h.nextId := fun eq => away (.inl (by
          simp [observe,got,eq,(out.fresh_generation got).1]))
        rw [out.lookup_after got,ite_eq_right ne]
        cases act with
        | fresh => rfl
        | resize ref =>
          exact h.free_other ref (fun eq => away (.inr (by simp [observe,got,generation,eq])))
  · intro _ member; cases member

def workAt (work : StepCost) (capacity : Nat → Nat) : StepCost := ⟨work.val ∘ capacity⟩
def spaceAt (space : CellCost) (capacity : Nat → Nat) : CellCost := ⟨space.val ∘ capacity⟩

theorem fresh (q : PreparedFresh ctx p test d y reply size capacity) :
    let w := workAt (Usage.freshWork p y.term) capacity
    let m := spaceAt (Usage.freshSpace p y.term).peak capacity
    CContext.Satisfies ctx (spec (fun _ => none) test d count size w m) writes
      (runs (fun _ => none) d count reply) w m (Usage.freshCharges p y.term d capacity) := by
  intro w m
  refine establish q.decision q.accepted q.additional ?_ ?_
  · intro i
    exact Nat.le_trans (q.fits i) (Nat.le_of_eq (Usage.fresh_space p y.term _).1.symm)
  · intro i h t act out req
    cases act with
    | resize _ => contradiction
    | fresh =>
      have zero : cells test (fun _ => 0) i = 0 := by simp [cells]
      exact (congrArg (t.liveCells + ·) zero).trans (q.live i out)

theorem resize (q : PreparedResize ctx p test base x d y reply size capacity) :
    let w := workAt (Usage.resizeWork p x.term y.term d) capacity
    let m := spaceAt (Usage.resizeSpace p x.term y.term).peak capacity
    let before := fun i => some (⟨prev,old i⟩ : Request)
    CContext.Satisfies ctx (spec before test d count size w m) writes
      (runs before d count reply) w m (Usage.resizeCharges p base x.term y.term d capacity) := by
  intro w m before
  refine establish q.decision q.accepted q.additional ?_ ?_
  · intro i
    exact Nat.le_trans (q.fits i) (Nat.le_of_eq (Usage.resize_space p x.term y.term _).1.symm)
  · intro i h t act out req
    cases act with
    | fresh => contradiction
    | resize ref =>
      cases Option.some.inj req
      exact q.live i out

/-- Release requires a live generation of the original declaration.
The input supplies its signed extent and generation number. -/
def releaseRuns (prev : ScalarDecl) : Behavior (Int × Nat) Unit State Observation :=
  fun r => ∃ (n : Int) (h : State) (ref : CDynamicMemoryBlock h ⟨prev,n⟩),
    r = ⟨(n,ref.id),h,(),h.free ref,⟨none,none,some ref.id⟩⟩

def releaseSpec (base : CVarRef (ScopedDraft scope) (CPointerType prev.type)) :
    Contract (Int × Nat) Unit State Nat Observation where
  requires arg h := h.lookup arg.2 = some ⟨prev,arg.1⟩
  ensures arg h _ t := t.lookup arg.2 = none ∧ t.liveCells + arg.1.toNat = h.liveCells ∧
    ∀ j, j ≠ arg.2 → t.lookup j = h.lookup j
  modifies arg _ j := j = arg.2
  history r := r.history = ⟨none,none,some r.input.2⟩ ∧ reserved r.history = 0
  time := (releaseWork base).val
  memory := (releaseSpace base).peak.val

theorem release (q : PreparedRelease ctx base) :
    CContext.Satisfies ctx (releaseSpec base) writes (releaseRuns prev)
      (releaseWork base) (releaseSpace base).peak (Usage.releaseCharges base) := by
  refine ⟨⟨?_,?_,?_,?_,?_,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,?_⟩,q.accepted,q.additional⟩
  · rintro ⟨n,j⟩ h live
    exact ⟨_,⟨n,h,⟨j,live⟩,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨_,_,ref,rfl⟩; exact ref.live
  · rintro _ ⟨_,h,ref,rfl⟩
    exact ⟨h.free_dead ref,(q.bounds ref 0).2,fun _ ne => h.free_other ref ne⟩
  · rintro _ ⟨_,_,ref,rfl⟩ j (wrong|eq)
    · contradiction
    · exact (Option.some.inj eq).symm
  · rintro _ ⟨_,_,ref,rfl⟩; exact ⟨rfl,rfl⟩
  · intro _ member; cases member

/-- A semantic cap applies to grants, including reservations that have
zero net growth. It imposes no limit on a refused request. -/
def cap (limit : I → Nat) : Clause (Inputs I) (Option Nat) State Observation :=
  fun behavior => ∀ r, behavior r → reserved r.history ≤ limit r.input.1

theorem cap_iff {before : I → Option Request} {work : StepCost} {space : CellCost}
    {charges : SourceCosts}
    (checked : CContext.Satisfies ctx (spec before test d count size work space)
      writes (runs before d count reply) work space charges)
    (entry : ∀ i, ∃ (h : State) (a : CAllocationAction h), previous a = before i)
    (limit : I → Nat) :
    CContext.Satisfies ctx ((spec before test d count size work space).extend (cap limit))
      writes (runs before d count reply) work space charges ↔
      ∀ i, cells test count i ≤ limit i := by
  rw [CContext.satisfies_extend_iff]
  constructor
  · rintro ⟨_,ok⟩ i
    obtain ⟨h,a,valid⟩ := entry i
    obtain ⟨r,run,input,_⟩ := checked.covers (i,generation a) h ⟨a,valid,rfl⟩
    have bound := ok r run
    rw [(checked.history r run).2.2.2.1,input] at bound
    exact bound
  · intro bound
    refine ⟨checked,fun r run => ?_⟩
    rw [(checked.history r run).2.2.2.1]
    exact bound _

theorem resize_cap_iff (q : PreparedResize ctx p test base x d y reply size capacity)
    (limit : I → Nat) :
    let w := workAt (Usage.resizeWork p x.term y.term d) capacity
    let m := spaceAt (Usage.resizeSpace p x.term y.term).peak capacity
    let before := fun i => some (⟨prev,old i⟩ : Request)
    CContext.Satisfies ctx ((spec before test d count size w m).extend (cap limit)) writes
      (runs before d count reply) w m (Usage.resizeCharges p base x.term y.term d capacity) ↔
      ∀ i, cells test count i ≤ limit i := by
  intro w m before
  apply cap_iff (resize q)
  intro i
  obtain ⟨h,⟨ref⟩⟩ := q.inhabited i
  exact ⟨h,.resize ref,rfl⟩

end LeanC.Contracts.Allocation

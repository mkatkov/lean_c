import LeanC.Contract.ByteOffset
import LeanC.Contract.Iteration

/-! Counted assignments to byte slices. The step relation uses only the
two operands, current memory and the actual cursor. The input snapshot
is used exclusively in the correctness proof. -/
namespace LeanC.ByteTransfer
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Heap
open LeanC.Contracts LeanC.IterationCost LeanC.LibcBuffer LeanC.LibcScan

abbrev Event := (Nat × Nat) × Int
def written (e : Event) (loc : Nat × Nat) := e.1 = loc

variable {h : CHeap scalarTarget} {dn : Int} {start n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents}
    {scope : List Type} {ctx : ScopedDraft scope}
    {addr : CExpr (ScopedDraft scope) (CPointerType CUInt8Type)}

def store (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (path : Pointer byte addr) (env : Fin n → IntegerBindings)
    (eval : Fin n → Contents → Int → Prop) : Behavior (Fin n) Unit Contents Event := fun r =>
  ∃ j : Fin dn.toNat, ∃ t x, Pointer.EvalIn (env r.input) dn.toNat start path j.val t ∧
    eval r.input r.initial x ∧ r.final = write r.initial dst j x ∧
    r.history = ((dst.id,j.val),x)

def entry (h : CHeap scalarTarget) (w : Contents) (y : Contents) :=
  y = w ∧ ValidContents h y

def footprint (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start n : Nat) (loc : Nat × Nat) :=
  loc.1 = dst.id ∧ start ≤ loc.2 ∧ loc.2 < start+n

variable (p : Plan w dst start n)

def Plan.post (y : Contents) :=
  y = p.final ∧ ValidContents h y ∧ LibcDifference.Slice y dst start p.xs

def Checked (ctx : ScopedDraft scope) (lhs rhs : CExpr (ScopedDraft scope) CUInt8Type)
    (body : Behavior (Fin n) Unit Contents Event) :=
  CContext.Satisfies ctx
    (Iteration.spec (entry h w) p.post (footprint dst start n) p.event lhs rhs)
    (Iteration.writes written) (Iteration.runs (entry h w) body)
    (work lhs rhs) (cells lhs rhs) (charges lhs rhs n)

theorem Checked.execute {lhs rhs : CExpr (ScopedDraft scope) CUInt8Type}
    {body : Behavior (Fin n) Unit Contents Event} (proof : Checked p ctx lhs rhs body)
    (ok : ValidContents h w) :
    Iteration.Steps body 0 w p.final (List.ofFn p.event) := by
  obtain ⟨r,run,_,initial⟩ := proof.toHolds.covers () w ⟨rfl,ok⟩
  have eq : r.final = p.final := (proof.toHolds.ensures _ run).1
  have hist : r.history = List.ofFn p.event := proof.toHolds.history _ run
  have actual := run.2
  rw [initial,eq,hist] at actual
  exact actual


theorem Checked.outcome {lhs rhs : CExpr (ScopedDraft scope) CUInt8Type}
    {body : Behavior (Fin n) Unit Contents Event} (proof : Checked p ctx lhs rhs body)
    (ok : ValidContents h w) {y : Contents} {events : List Event}
    (steps : Iteration.Steps body 0 w y events) :
    p.post y ∧ events = List.ofFn p.event := by
  let r : Run Unit Unit Contents (List Event) := ⟨(),w,(),y,events⟩
  have run : Iteration.runs (entry h w) body r := ⟨⟨rfl,ok⟩,steps⟩
  exact ⟨proof.toHolds.ensures _ run,proof.toHolds.history _ run⟩

private def one (lhs rhs : CExpr (ScopedDraft scope) CUInt8Type) :
    Contract (Fin n) Unit Contents (Nat × Nat) Event where
  requires i := p.Inv i.val
  ensures i y _ after := after = write y dst (p.cell i) (p.value i)
  modifies i _ := written (p.event i)
  history r := r.history = p.event r.input
  time := (bodyWork lhs rhs).val
  memory := (bodyCells lhs rhs).val

private theorem checkStore {path : Pointer byte addr} {env : Fin n → IntegerBindings}
    {eval : Fin n → Contents → Int → Prop} {rhs : CExpr (ScopedDraft scope) CUInt8Type}
    (paid : Admitted ctx (.deref addr) rhs n)
    (address : ∀ i, Pointer.EvalIn (env i) dn.toNat start path (p.cell i).val 0)
    (reads : ∀ i y x, eval i y x ↔ p.read y (p.pos i) = some x) :
    Checked p ctx (.deref addr) rhs (store dst start path env eval) := by
  have result : ∀ r, Iteration.onInvariant p.Inv (store dst start path env eval) r →
      r.final = write r.initial dst (p.cell r.input) (p.value r.input) ∧
      r.history = p.event r.input := by
    rintro r ⟨inv,j,t,x,ptr,read,after,hist⟩
    have cell : j = p.cell r.input := Fin.ext (ptr.unique (address _)).1
    have val : x = p.value r.input :=
      Option.some.inj (((reads _ _ _).mp read).symm.trans (p.load inv))
    subst j x
    exact ⟨after,hist⟩
  apply Iteration.construct (one := one p (.deref addr) rhs) (inv := p.Inv) paid
  · intro pos
    have adm := (paid.body pos).admission
    refine ⟨⟨?_,fun _ run => run.1,fun _ run => (result _ run).1,?_,
      fun _ run => (result _ run).2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,
      by simp [one]⟩,adm.1,adm.2⟩
    · intro i y inv
      exact ⟨⟨i,y,(),write y dst (p.cell i) (p.value i),p.event i⟩,
        ⟨inv,p.cell i,0,p.value i,address i,(reads _ _ _).mpr (p.load inv),rfl,rfl⟩,rfl,rfl⟩
    · intro r run j hit
      rw [(result _ run).2] at hit
      exact hit
  · exact fun _ _ inv => inv
  · intro r inv after hist
    refine ⟨?_,hist⟩
    change r.final = write _ _ _ _ at after
    rw [after]
    exact p.step inv
  · rintro _ ⟨rfl,ok⟩
    exact p.initial ok
  · exact fun _ inv => ⟨p.end_eq inv,inv.valid,p.finish inv⟩
  · exact fun i j hit => (p.writes_iff (g := j.1) (j := j.2)).mp ⟨i,hit⟩

def fillDst := ByteOffset.cell LibcBuffer.path

def fillBody (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start n : Nat) (c : Int) :
    Behavior (Fin n) Unit Contents Event :=
  store dst start LibcBuffer.path (LibcLoop.env c)
    (fun i _ x => LibcMemchr.needle.Evaluates (LibcLoop.env c i) x)

theorem checkFill {ctx : ScopedDraft LibcBuffer.scope} {c : Int}
    (fits : start+n ≤ dn.toNat) (arg : InRange .s32 c)
    (paid : Admitted ctx fillDst LibcMemchr.needle.expr n) :
    Checked (fill w dst start n fits c) ctx fillDst LibcMemchr.needle.expr
      (fillBody dst start n c) := by
  apply checkStore _ paid
  · intro i
    have bound := LibcLimits.extent_bound dst fits
    have pos : InRange .u64 i.val := by
      change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
      omega
    change Pointer.EvalIn _ _ _ _ (start+i.val) _
    exact .add (.var (by omega)) (.integer (.temp _ rfl pos)) (by omega) (by omega)
  · intro i y x
    have actual : LibcMemchr.needle.Evaluates (LibcLoop.env c i) (convertInt .u8 c) :=
      .cast .u8 (.temp _ rfl arg)
    change _ ↔ some (convertInt .u8 c) = some x
    rw [Option.some.injEq]
    exact ⟨fun a => Option.some.inj (actual.correct.symm.trans a.correct),fun eq => eq ▸ actual⟩

variable {sn : Int} {src : CDynamicMemoryBlock h ⟨byte,sn⟩} {off : Nat}
    {xs : Bytes n} {backward : Bool}

def copyBody (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) (backward : Bool) :
    Behavior (Fin n) Unit Contents Event :=
  store dst start (ByteOffset.path backward ⟨0,rfl⟩) ByteOffset.bindings
    (fun i y => ByteOffset.operand y src off backward ⟨1,rfl⟩ i)

/-- One construction for disjoint copies and both orders of a move.
Choosing the order dynamically is a separate operation with its own cost. -/
theorem checkCopy {ctx : ScopedDraft ByteOffset.scope}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (safe : SafeOrder dst start src off n backward)
    (paid : Admitted ctx (ByteOffset.dst backward) (ByteOffset.src backward) n) :
    Checked (fromSlice dst start fits ok source safe) ctx
      (ByteOffset.dst backward) (ByteOffset.src backward) (copyBody dst start src off n backward) :=
  checkStore _ paid (ByteOffset.address dst fits backward ⟨0,rfl⟩)
    (fun i y x => ByteOffset.operand_iff y src source.1 backward ⟨1,rfl⟩ i x)

end LeanC.ByteTransfer

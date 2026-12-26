import LeanC.MemoryWriter

/-! A writer returns its incoming destination and publishes the
individual stores in execution order. The move's internal direction
search remains available in the underlying execution witness. -/
namespace LeanC.MemoryWriter
open LeanC.Clight.IntegerModel LeanC.Native.Heap LeanC.LibcScan
open LeanC.Contracts LeanC.ByteTransfer
open LeanC.LibcBuffer (byte)

variable {h : CHeap scalarTarget} {dn sn : Int} {n start off : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {src : CDynamicMemoryBlock h ⟨byte,sn⟩}
    {w : Contents} {xs : Bytes n}

abbrev Call := Behavior Unit (Nat × Nat) Contents (List Event)

def spec (op : MemoryWriter) (p : Plan w dst start n) :
    Contract Unit (Nat × Nat) Contents (Nat × Nat) (List Event) where
  requires _ := entry h w
  ensures _ _ result y := result = (dst.id,start) ∧ p.post y
  modifies _ _ := footprint dst start n
  history r := r.history = List.ofFn p.event
  time := op.work.val
  memory := op.cells.val

def returning {E : Type} (ptr : Nat × Nat) (stores : E → List Event)
    (run : Behavior Unit Unit Contents E) : Call := fun r =>
  ∃ log, run ⟨r.input,r.initial,(),r.final,log⟩ ∧ r.result = ptr ∧ r.history = stores log

def fillRuns (w : Contents) (dst : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start n : Nat) (c : Int) : Call :=
  returning (dst.id,start) id (Iteration.runs (entry h w) (fillBody dst start n c))

def copyRuns (w : Contents) (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) : Call :=
  returning (dst.id,start) id (Iteration.runs (entry h w) (copyBody dst start src off n false))

def moveRuns (w : Contents) (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) : Call :=
  returning (dst.id,start) Prod.snd (MoveDirection.runs w dst start src off n)

private theorem activate {op : MemoryWriter} {ctx : Nat → ScopedDraft op.scope}
    (ready : op.Ready ctx) (p : Plan w dst start n)
    {E : Type} {run : Behavior Unit Unit Contents E}
    {body : Contract Unit Unit Contents (Nat × Nat) E} (stores : E → List Event)
    {cost : SourceCosts}
    (check : CContext.Satisfies (ctx n) body (fun log => Iteration.writes written (stores log))
      run op.bodyWork op.bodyCells cost)
    (pre : ∀ i y, body.requires i y = entry h w y)
    (post : ∀ i y u z, body.ensures i y u z → p.post z)
    (trace : ∀ r, body.history r → stores r.history = List.ofFn p.event) :
    CContext.Satisfies (ctx n) (spec op p) (Iteration.writes written)
      (returning (dst.id,start) stores run) op.work op.cells (op.price n) := by
  have logs : ∀ r, returning (dst.id,start) stores run r → r.history = List.ofFn p.event := by
    rintro r ⟨_,actual,_,eq⟩
    exact eq.trans (trace _ (check.history _ actual))
  refine ⟨⟨?_,?_,?_,?_,logs,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [spec]⟩,
    (ready.accepted n).1,(ready.accepted n).2⟩
  · intro i y ok
    obtain ⟨⟨j,z,⟨⟩,after,log⟩,actual,a,b⟩ := check.covers i y ((pre i y).mpr ok)
    exact ⟨⟨j,z,(dst.id,start),after,stores log⟩,⟨log,actual,rfl,rfl⟩,a,b⟩
  · rintro r ⟨_,actual,_,_⟩
    exact (pre _ _).mp (check.allowed _ actual)
  · rintro r ⟨_,actual,ptr,_⟩
    exact ⟨ptr,post _ _ _ _ (check.ensures _ actual)⟩
  · rintro r actual j ⟨e,mem,eq⟩
    rw [logs r actual,List.mem_ofFn] at mem
    obtain ⟨i,rfl⟩ := mem
    exact (p.writes_iff (g := j.1) (j := j.2)).mp ⟨i,eq⟩

theorem fill_correct {ctx : Nat → ScopedDraft LibcBuffer.scope} {c : Int}
    (ready : fill.Ready ctx) (fits : start+n ≤ dn.toNat) (arg : InRange .s32 c) :
    CContext.Satisfies (ctx n) (spec .fill (ByteTransfer.fill w dst start n fits c))
      (Iteration.writes written) (fillRuns w dst start n c) fill.work fill.cells (fill.price n) :=
  activate ready _ id (checkFill fits arg (ready.body n)) (fun _ _ => rfl)
    (fun _ _ _ _ a => a) (fun _ a => a)

theorem copy_correct {ctx : Nat → ScopedDraft ByteOffset.scope}
    (ready : copy.Ready ctx) (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (apart : Disjoint dst start src off n) :
    CContext.Satisfies (ctx n) (spec .copy (ByteTransfer.copy dst start fits ok source apart))
      (Iteration.writes written) (copyRuns w dst start src off n) copy.work copy.cells (copy.price n) :=
  activate ready _ id (checkCopy fits ok source (apart.safe false) (ready.body n))
    (fun _ _ => rfl) (fun _ _ _ _ a => a) (fun _ a => a)

theorem move_correct {ctx : Nat → ScopedDraft ByteOffset.scope}
    (ready : move.Ready ctx) (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) :
    CContext.Satisfies (ctx n) (spec .move (ByteTransfer.move dst start fits ok source))
      (Iteration.writes written) (moveRuns w dst start src off n) move.work move.cells (move.price n) :=
  activate ready _ Prod.snd (MoveDirection.construct fits ok source (ready.body n))
    (fun _ _ => rfl) (fun _ _ _ _ a => a) (fun _ a => a.2.2)

/-- Uniform publication at the full function boundary. A transfer
requires initialized source bytes. Only copy requires separation. -/
def Correct (op : MemoryWriter) (ctx : Nat → ScopedDraft op.scope) (n : Nat) : Prop :=
  ∀ {h : CHeap scalarTarget} {dn : Int} {start : Nat}
    (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (w : Contents) (fits : start+n ≤ dn.toNat),
    let meets := fun (p : Plan w dst start n) (run : Call) =>
      CContext.Satisfies (ctx n) (spec op p) (Iteration.writes written)
        run op.work op.cells (op.price n)
    match op with
    | .fill => ∀ c, InRange .s32 c →
        meets (ByteTransfer.fill w dst start n fits c) (fillRuns w dst start n c)
    | .copy => ∀ {sn : Int} {src : CDynamicMemoryBlock h ⟨byte,sn⟩} {off : Nat}
        {xs : Bytes n} (ok : ValidContents h w) (s : LibcDifference.Slice w src off xs)
        (apart : Disjoint dst start src off n),
        meets (ByteTransfer.copy dst start fits ok s apart) (copyRuns w dst start src off n)
    | .move => ∀ {sn : Int} {src : CDynamicMemoryBlock h ⟨byte,sn⟩} {off : Nat}
        {xs : Bytes n} (ok : ValidContents h w) (s : LibcDifference.Slice w src off xs),
        meets (ByteTransfer.move dst start fits ok s) (moveRuns w dst start src off n)

theorem correct (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx)
    (n : Nat) : op.Correct ctx n := by
  intro h dn start dst w fits
  cases op with
  | fill => exact fun _ arg => fill_correct paid fits arg
  | copy => exact fun ok s apart => copy_correct paid fits ok s apart
  | move => exact fun ok s => move_correct paid fits ok s

end LeanC.MemoryWriter

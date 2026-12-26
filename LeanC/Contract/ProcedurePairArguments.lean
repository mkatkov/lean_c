import LeanC.Contract.Arguments
import LeanC.Contract.ProcedureSemantics

/-! The two expressions share a pointer and the saved scalar. Each integer
argument reads the current frame. A call replaces the root or the count. -/
namespace LeanC.Procedure.Pair
open LeanC.Contracts LeanC.Contracts.Arguments LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.LibcBuffer (byte)
open LeanC.LibcScan
open LeanC.LibcDifference (Slice)

variable {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {gs : List Type} {a b : Procedure} {route : Route}

/-- The base is the number of globals preceding the three formals. -/
def frame (base id start : Nat) (c : Int) (n : Nat) : Arguments.Frame where
  pointers i := if i = base then some (id,start) else none
  integers i := if i = base+1 then some (.s32,c) else if i = base+2 then some (.u64,n) else none
  separate i := by
    by_cases eq : i = base
    · exact .inr (by simp [eq])
    · exact .inl (by simp [eq])

theorem update_count (base id start : Nat) (c : Int) (n m : Nat) :
    (frame base id start c m).pointers = (frame base id start c n).pointers ∧
    (frame base id start c m).integers =
      fun i => if i = base+2 then some (IntKind.u64,(m : Int)) else (frame base id start c n).integers i := by
  refine ⟨rfl,?_⟩
  funext i
  by_cases eq : i = base+2 <;> simp [frame,eq]

/-- Recover the pointer, scalar and size from one frame. The quote uses
the value of the actual count operand, even at a repeated call site. -/
def Bound (ctx : ScopedDraft (gs ++ RecordClient.formals))
    (slot : Ref gs route) (a : Procedure) (arg : Argument gs)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (c : Int) (n : Nat) : Prop :=
  let f := frame gs.length ref.id start c n
  PointerAt f (call slot a arg) 0 ref start true ∧
  SizedCall.integerArgument (call slot a arg) 1 arg.term f.integers (arg.value n c) ∧
  IntegerAt f (call slot a arg) 2 .u64 n ∧
  CountedAt ctx f (call slot a arg) 2 (site slot a) a.price n

theorem bound {ctx : ScopedDraft (gs ++ RecordClient.formals)}
    {slot : Ref gs route} {arg : Argument gs}
    (paid : CExpr.ResourceProof ctx (call slot a arg))
    (covered : ctx.coversCall (gs ++ RecordClient.formals) (site slot a) (a.price n))
    (s : Slice w ref start xs) (range : InRange .s32 c) :
    Bound ctx slot a arg ref start c n := by
  have count : IntegerAt (frame gs.length ref.id start c n) (call slot a arg) 2 .u64 n :=
    ⟨gs.length+2,rfl,by simp [frame],s.length,HEq.rfl⟩
  exact ⟨⟨gs.length,rfl,by simp [frame],Nat.le_trans (Nat.le_add_right _ _) s.1⟩,
    ⟨HEq.rfl,arg.evaluates n c s.length range⟩,count,
    ⟨single slot a arg,count.count,paid,covered⟩⟩

/-- Each actual run selects an admitted outcome. In particular the second
frame binds the count to the live prefix length and the slice to the heap
*after* the first call. The activation charge uses that same outcome. -/
theorem checked {p : Pair route} {ctx : Nat → p.Local}
    (left : a.Invocation route) (right : b.Invocation .count) (paid : p.Admitted a b ctx)
    {r : Run Int Nat Contents ProcedureSequence.History}
    (run : (Invocation.compose left right p paid).semantics.runs ref start xs r) :
    ∃ k : Fin (n+1), ∃ ys : Bytes k.val, ∃ y u v,
      Bound (ctx n) p.first a p.before ref start r.input n ∧
      left.semantics.runs ref start xs ⟨p.before.value n r.input,r.initial,k.val,y,u⟩ ∧
      Slice y ref start ys ∧
      Bound (ctx n) p.second b p.after ref start r.input k.val ∧
      right.semantics.runs ref start ys ⟨p.after.value k.val r.input,y,r.result,r.final,v⟩ ∧
      r.history = u ++ v ∧
      (ctx n).requiresResources ((p.body a b).activation (n := n) k) := by
  obtain ⟨m,ys,y,u,v,⟨range,first⟩,s,⟨_,second⟩,hist⟩ := run
  have ok := left.semantics.safe first
  let k : Fin (n+1) := ⟨m,Nat.lt_succ_of_le ok.le⟩
  exact ⟨k,ys,y,u,v,bound (paid.first n) (paid.left n) ok.pre.2.1 range,
    first,s,bound (paid.second n) (paid.right n k) s range,
    second,hist,(paid.additional n k).2⟩

/-- In the address route the destination returned by the actual writer
supplies the next pointer operand. The original count survives and the
next slice must be established in the writer's final heap. -/
theorem checked_address {p : Pair .address} {ctx : Nat → p.Local}
    (left : a.Invocation .address) (right : b.Invocation .count) (paid : p.Admitted a b ctx)
    {r : Run Int Nat Contents ProcedureSequence.History}
    (run : (Invocation.compose left right p paid).semantics.runs ref start xs r) :
    ∃ ptr log, ∃ ys : Bytes n, ∃ y v,
      MemoryWriter.fillRuns r.initial ref start n (p.before.value n r.input)
        ⟨(),r.initial,ptr,y,log⟩ ∧
      ptr = (ref.id,start) ∧
      PointerAt (frame p.globals.length ptr.1 ptr.2 r.input n) (call p.second b p.after) 0
        ref start true ∧
      Slice y ref start ys ∧ Bound (ctx n) p.second b p.after ref start r.input n ∧
      right.semantics.runs ref start ys ⟨p.after.value n r.input,y,r.result,r.final,v⟩ ∧
      r.history = ([],log) :: v ∧
      (ctx n).requiresResources ((p.body a b).activation (n := n) (Fin.last n)) := by
  obtain ⟨k,ys,y,u,v,_,l,s,second,last,hist,accepted⟩ := checked left right paid run
  obtain ⟨len,ptr,log,writer,addr,trace⟩ := left.address_result l
  have eq : k = Fin.last n := Fin.ext len
  subst k
  subst ptr
  change u = [([],log)] at trace
  rw [trace] at hist
  exact ⟨_,log,ys,y,v,writer,rfl,second.1,s,second,last,hist,accepted⟩

/-- A different live allocation or offset cannot justify the continuation
operand, even when it has the same bytes, length and activation price. -/
theorem reject_address {p : Pair .address} {ctx : Nat → p.Local}
    (left : a.Invocation .address) (right : b.Invocation .count) (paid : p.Admitted a b ctx)
    {r : Run Int Nat Contents ProcedureSequence.History}
    (run : (Invocation.compose left right p paid).semantics.runs ref start xs r)
    {dn' : Int} (other : CDynamicMemoryBlock h ⟨byte,dn'⟩) (off : Nat)
    (different : ref.id ≠ other.id ∨ start ≠ off) :
    ∃ ptr log y,
      MemoryWriter.fillRuns r.initial ref start n (p.before.value n r.input)
        ⟨(),r.initial,ptr,y,log⟩ ∧
      ¬ PointerAt (frame p.globals.length ptr.1 ptr.2 r.input n) (call p.second b p.after) 0
        other off true := by
  obtain ⟨ptr,log,_,y,_,writer,_,actual,_⟩ := checked_address left right paid run
  refine ⟨ptr,log,y,writer,fun claimed => ?_⟩
  have eq := actual.unique claimed
  exact different.elim (fun ne => ne eq.1) (fun ne => ne eq.2)

end LeanC.Procedure.Pair

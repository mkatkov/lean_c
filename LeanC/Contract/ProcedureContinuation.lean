import LeanC.Contract.Dependent
import LeanC.Contract.ProcedureSemantics

/-! Interpret the checked pair as an instance of dependent contract
binding. The producer keeps the caller's input. The continuation
receives the evaluated scalar together with the current prefix length. -/
namespace LeanC.ProcedureSequence
open Contracts Native.Heap Clight.IntegerModel LibcBuffer LibcScan ByteTransfer
open LibcDifference (Slice)
variable {h : CHeap scalarTarget} {dn : Int} (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) {n : Nat} (xs : Bytes n)

namespace Semantics
variable (b : Semantics)

/-- At the call boundary, the actual count must agree with the result
index. The bytes are recovered from the continuation's initial state. -/
def resumed (m : Nat) : Behavior (Int × Nat) Nat Contents History := fun r =>
  r.input.2 = m ∧ ∃ ys : Bytes m, Slice r.initial ref start ys ∧
    b.runs ref start ys ⟨r.input.1,r.initial,r.result,r.final,r.history⟩

def continuation (m : Nat) (work : StepCost) (cells : CellCost) :
    Contract (Int × Nat) Nat Contents (Nat × Nat) History where
  requires i w := i.2 = m ∧ ValidContents h w ∧ InRange .s32 i.1 ∧
    ∃ ys : Bytes m, Slice w ref start ys
  ensures i w k y := ∃ log, b.resumed ref start m ⟨i,w,k,y,log⟩
  modifies _ _ := footprint ref start m
  history := b.resumed ref start m
  time := work.val
  memory := cells.val

theorem continuation_holds (m : Nat) (work : StepCost) (cells : CellCost) :
    Holds (b.continuation ref start m work cells) writes (b.resumed ref start m) work cells := by
  refine ⟨?_,?_,fun r run => ⟨r.history,run⟩,?_,fun _ run => run,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,fun _ h => False.elim (List.not_mem_nil h)⟩
  · rintro i w ⟨eq,ok,arg,ys,s⟩
    obtain ⟨len,y,log,run⟩ := b.covers ok s arg
    exact ⟨⟨i,w,len,y,log⟩,⟨eq,ys,s,run⟩,rfl,rfl⟩
  · rintro r ⟨eq,ys,s,run⟩
    exact ⟨eq,(b.safe run).pre.1,(b.safe run).pre.2.2,ys,s⟩
  · rintro r ⟨_,_,_,run⟩
    exact (b.safe run).modifies

end Semantics

open Procedure in
/-- The block uses the actual operand costs. Any additional relational
clause is checked on the complete behavior, including both call logs. -/
theorem bind_calls_iff {a b : Procedure} {route : Route}
    (left : a.Invocation route) (right : b.Invocation .count) (p : Pair route) {ctx} (paid : p.Admitted a b ctx)
    (extra : List (Clause Int Nat Contents History)) :
    let d := left.compose right p paid
    let l := Pair.call p.first a p.before
    let r := Pair.call p.second b p.after
    let body := p.body a b
    let contract := d.semantics.spec body.blockWork body.blockCells ref start xs
    (Holds {contract with extensions := extra} writes (d.semantics.runs ref start xs)
      body.blockWork body.blockCells ∧
      ∀ {u} {x y : CExpr.Usage}, (left.semantics.adapt p.before).runs ref start xs u →
        x.Fits ((l.resource CExpr.work).val n) ((l.resource CExpr.scratch).val n) →
        y.Fits ((r.resource CExpr.work).val u.result) ((r.resource CExpr.scratch).val u.result) →
        (x.seq y).Fits (body.blockWork.val n) (body.blockCells.val n)) ↔
      ∀ q ∈ extra, q (d.semantics.runs ref start xs) := by
  intro d l r body contract
  let first := left.semantics.adapt p.before
  let last := right.semantics
  let select := fun (m : Nat) (c : Int) (_ : Contents) => (p.after.value m c,m)
  refine bindArguments_iff (J := fun _ => Int × Nat) (Y := fun _ => Nat)
    select (first.holds (l.resource CExpr.work) (l.resource CExpr.scratch) ref start xs)
    (fun m => last.continuation_holds ref start m (r.resource CExpr.work) (r.resource CExpr.scratch))
    {contract with extensions := extra} (d.semantics.runs ref start xs) (fun _ y => y)
    ?_ rfl ?_ ?_ ?_ ?_ ?_ (fun _ _ => n) (fun _ i => i.2)
    (r.resource CExpr.work) (r.resource CExpr.scratch) ?_ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)
  · intro t
    constructor
    · rintro ⟨m,ys,y,u,v,one,s,⟨_,two⟩,hist⟩
      exact ⟨⟨t.input,t.initial,m,y,u⟩,⟨select m t.input y,y,t.result,t.final,v⟩,
        one,⟨rfl,ys,s,two⟩,rfl,rfl,by rw [← hist]⟩
    · rintro ⟨u,v,one,⟨_,ys,s,two⟩,i,w,rfl⟩
      rw [w] at s
      rw [i,w] at two
      exact ⟨u.result,ys,u.final,u.history,v.history,one,s,⟨(first.safe one).pre.2.2,two⟩,rfl⟩
  · intro u permitted
    have ok := first.safe permitted.2.2.2
    obtain ⟨ys,s⟩ := ok.prefix
    exact ⟨rfl,ok.valid,(p.after.evaluates _ _ s.length ok.pre.2.2).range,ys,s⟩
  · rintro u v j ⟨e,mem,write⟩
    exact (List.mem_append.mp mem).imp (fun h => ⟨e,h,write⟩) (fun h => ⟨e,h,write⟩)
  · rintro i w m y k z ⟨u,one⟩ ⟨v,_,ys,s,two⟩
    exact ⟨u ++ v,m,ys,y,u,v,one,s,⟨(first.safe one).pre.2.2,two⟩,rfl⟩
  · rintro i w m y j ⟨u,one⟩ (before|⟨id,lo,hi⟩)
    · exact before
    · exact ⟨id,lo,Nat.lt_of_lt_of_le hi (Nat.add_le_add_left (first.safe one).le _)⟩
  · rintro u v one ⟨_,ys,s,two⟩ i w
    rw [w] at s
    rw [i,w] at two
    exact ⟨u.result,ys,u.final,u.history,v.history,one,s,⟨(first.safe one).pre.2.2,two⟩,rfl⟩
  · intro u permitted
    have le := right.increasing (first.safe permitted.2.2.2).le
    change (r.resource CExpr.work).val u.result ≤ _ ∧ (r.resource CExpr.scratch).val u.result ≤ _
    unfold r
    have := Pair.call_cost p.second b p.after u.result
    have := Pair.call_cost p.second b p.after n
    omega

end LeanC.ProcedureSequence

import LeanC.Contract.ProcedureContinuation
import LeanC.Contract.ProcedureCall

/-! Resource extensions on a composition. The context prices individual
expressions before the result count is known. Each outcome also pays both
calls at their selected sizes, including their operands and dispatch. -/
namespace LeanC.Procedure.Pair
open CResource CExpr SizedCall

variable {a b : Procedure} {route : Route} {p : Pair route} {ctx : Nat → p.Local}
    {R : Type} [CResourceType R] [CResource R] (law : SourceLaw R)

/-- Charge a path in each call independently, then return from the caller. -/
def paths (p : Pair route) (a b : Procedure) (model : SourceCharges R) {n} (k : Fin (n+1)) :
    Paths law :=
  seqCombine
    (seqCombine
      (operationPaths law (quote p.first.toNat a.price id n model) (call p.first a p.before) none)
      (operationPaths law (quote p.second.toNat b.price id k.val model) (call p.second b p.after) none))
    (.single (model.returning RecordClient.formals.length))

theorem paths_fit (p : Pair route) (a b : Procedure) (model : SourceCharges R) {n} (k : Fin (n+1)) :
    (p.paths law a b model k).Fits ((p.body a b).activation (n := n) k model) :=
  ((operationPaths_fits (source := call p.first a p.before) (write := none) law
      (quote p.first.toNat a.price id n model)).seq
    (operationPaths_fits (source := call p.second b p.after) (write := none) law
      (quote p.second.toNat b.price id k.val model))).seq (Paths.single_fits _)

/-- For a least merge and a monotone right provider, checking one
activation suffices. This proof does not evaluate the list of sizes. -/
theorem full_iff (p : Pair route) (a b : Procedure) (model : SourceCharges R) (n : Nat)
    (least : ∀ x y z, law.covers x z → law.covers y z → law.covers (merge x y) z)
    (mono : ∀ k : Fin (n+1), law.covers (b.price k.val model) (b.price n model))
    (cap : R) :
    law.covers ((p.body a b).price n model) cap ↔
    law.covers ((p.body a b).activation (n := n) (Fin.last n) model) cap := by
  refine ⟨fun paid => law.trans ((p.body a b).covered law model (n := n) (Fin.last n)) paid,?_⟩
  intro paid
  apply (Alternatives.price_iff model (sizes n) (p.body a b).activation law least cap).mpr
  intro k
  refine law.trans ?_ paid
  have call : law.covers (charge p.second b p.after k.val model) (charge p.second b p.after n model) := by
    rw [charge_eq,charge_eq]
    exact law.seq (law.refl _) (law.seq (law.refl _)
      (law.seq (law.refl _) (law.seq (mono k) (law.refl _))))
  exact law.seq (law.seq (law.refl (charge p.first a p.before n model)) call)
    (law.refl (model.returning RecordClient.formals.length))

variable (prices : Nat → SourceCharges R) (limit : Nat → R)

/-- Exact premises for adding one model, retaining any previous ones.
No monotonicity in the count or closure under merge is assumed. -/
theorem limiting_iff :
    p.Admitted a b (fun n => (ctx n).limiting (prices n) law (limit n)) ↔
    p.Admitted a b ctx ∧
    ∀ n, law.covers ((call p.first a p.before).operationCharges none (prices n)) (limit n) ∧
      law.covers ((call p.second b p.after).operationCharges none (prices n)) (limit n) ∧
      law.covers (a.price n (prices n))
        ((prices n).invoke (p.globals ++ RecordClient.formals) (site p.first a)) ∧
      (∀ k : Fin (n+1), law.covers (b.price k.val (prices n))
        ((prices n).invoke (p.globals ++ RecordClient.formals) (site p.second b)) ∧
        law.covers ((p.body a b).charges (n := n) k (prices n)) (limit n) ∧
        law.covers ((p.body a b).activation (n := n) k (prices n)) (limit n)) ∧
      law.covers ((p.body a b).price n (prices n)) (limit n) := by
  constructor
  · intro paid
    refine ⟨⟨fun n => ((ResourceProof.limiting_iff law (prices n)).mp (paid.first n)).1,
      fun n => ((ResourceProof.limiting_iff law (prices n)).mp (paid.second n)).1,
      fun n => (paid.left n).1,fun n k => (paid.right n k).1,paid.accepted,
      fun n k => ⟨(paid.additional n k).1.1,(paid.additional n k).2.1⟩,
      fun n => (paid.uniform n).1⟩,?_⟩
    exact fun n => ⟨(paid.first n).additional.2,(paid.second n).additional.2,(paid.left n).2,
      fun k => ⟨(paid.right n k).2,(paid.additional n k).1.2,(paid.additional n k).2.2⟩,
      (paid.uniform n).2⟩
  · rintro ⟨base,ok⟩
    refine ⟨fun n => (ResourceProof.limiting_iff law (prices n)).mpr ⟨base.first n,(ok n).1⟩,
      fun n => (ResourceProof.limiting_iff law (prices n)).mpr ⟨base.second n,(ok n).2.1⟩,
      fun n => ⟨base.left n,(ok n).2.2.1⟩,fun n k => ⟨base.right n k,((ok n).2.2.2.1 k).1⟩,
      base.accepted,?_,fun n => ⟨base.uniform n,(ok n).2.2.2.2⟩⟩
    intro n k
    obtain ⟨_,body,act⟩ := (ok n).2.2.2.1 k
    exact ⟨⟨(base.additional n k).1,body⟩,⟨(base.additional n k).2,act⟩⟩


open Contracts Native.Heap LibcScan in
/-- One witness ties the two behaviors, the operand bindings, the
standard usage and the extension paths to the same intermediate count.
The extension fits both the published price and the caller's cap. -/
theorem costs_of_run {h : CHeap scalarTarget} {dn : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,dn⟩} {xs : Bytes n}
    (left : a.Invocation route) (right : b.Invocation .count)
    (paid : p.Admitted a b (fun n => (ctx n).limiting (prices n) law (limit n)))
    {r : Run Int Nat Contents ProcedureSequence.History}
    (run : (Invocation.compose left right p paid).semantics.runs ref start xs r) :
    let localCtx := (ctx n).limiting (prices n) law (limit n)
    let proc := p.body a b
    ∃ k : Fin (n+1), ∃ ys : Bytes k.val, ∃ y u v,
      Bound localCtx p.first a p.before ref start r.input n ∧
      left.semantics.runs ref start xs ⟨p.before.value n r.input,r.initial,k.val,y,u⟩ ∧
      LibcDifference.Slice y ref start ys ∧
      Bound localCtx p.second b p.after ref start r.input k.val ∧
      right.semantics.runs ref start ys ⟨p.after.value k.val r.input,y,r.result,r.final,v⟩ ∧
      r.history = u ++ v ∧
      (proc.usageAt (n := n) k).Fits (proc.work.val n) (proc.cells.val n) ∧
      (p.paths law a b (prices n) k).Fits (proc.price n (prices n)) ∧
      (p.paths law a b (prices n) k).Fits (limit n) := by
  obtain ⟨k,ys,y,u,v,first,l,s,second,last,hist,_⟩ := checked left right paid run
  have published := (p.paths_fit law a b (prices n) k).weaken
    ((p.body a b).covered law (prices n) (n := n) k)
  refine ⟨k,ys,y,u,v,first,l,s,second,last,hist,?_,published,published.weaken (paid.uniform n).2⟩
  have composed := (ProcedureSequence.bind_calls_iff ref start xs left right p paid []).mpr
    (fun _ h => False.elim (List.not_mem_nil h))
  have before : (left.semantics.adapt p.before).runs ref start xs ⟨r.input,r.initial,k.val,y,u⟩ :=
    ⟨((left.compose right p paid).semantics.safe run).pre.2.2,l⟩
  have fit := composed.2 before ((call p.first a p.before).resource_fits n)
    ((call p.second b p.after).resource_fits k.val)
  obtain ⟨x,z,used⟩ := fit.1
  refine ⟨⟨_,_,x,z,used,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,actual,rfl,rfl⟩
  exact ⟨Nat.add_le_add_right (fit.2 actual).1 1,Nat.add_le_add_right (fit.2 actual).2 3⟩

end LeanC.Procedure.Pair

import LeanC.ExprUsage
import LeanC.Func

namespace LeanC
open CExpr

/-- The return keeps every declared parameter live, for either input judgment. -/
private def activationUsage {ts : List Type} {α : Type} [IsCType α]
    (body : CExpr (ScopedDraft ts) α) (n : Nat) : Usage := fun t m =>
  ∃ a b, body.usage n a b ∧ t = a + 1 ∧ m = b + ts.length

private theorem activationUsage_fits {ts : List Type} {α : Type} [IsCType α]
    (body : CExpr (ScopedDraft ts) α) (n : Nat) :
    (activationUsage body n).Fits (CFunc.returnWork body n) (CFunc.returnCells body n) := by
  obtain ⟨⟨t,m,path⟩,fits⟩ := body.usage_fits n
  refine ⟨⟨t+1,m+ts.length,t,m,path,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,actual,rfl,rfl⟩
  exact ⟨Nat.succ_le_succ (fits actual).1,Nat.add_le_add_right (fits actual).2 _⟩

/-- The invocation and consumer use reusable scratch. A fresh saved
result and all formals remain reserved across this block. -/
def LocalBinding.Body.usage {gs ts : List Type} {α : Type} [IsCType α]
    (b : LocalBinding.Body gs ts α CInt32Type) (n : Nat) : Usage := fun t m =>
  ∃ w s, b.paths n w s ∧
    t = w + 1 ∧ m = s + b.saved + ts.length

theorem LocalBinding.Body.usage_fits {gs ts : List Type} {α : Type} [IsCType α]
    (b : LocalBinding.Body gs ts α CInt32Type) (n : Nat) :
    (b.usage n).Fits (b.work.val n) (b.cells.val n) := by
  obtain ⟨⟨w,s,actual⟩,fits⟩ := b.fits n
  refine ⟨⟨_,_,w,s,actual,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,path,rfl,rfl⟩
  exact ⟨Nat.succ_le_succ (fits path).1,Nat.add_le_add_right (Nat.add_le_add_right (fits path).2 _) _⟩

/-- During an executable return the parameter cells remain live for the
whole expression. A measured entry describes only the paths of its expression.
An external entry permits any cost within its explicit contract. -/
def CFunc.usage (f : CFunc) (n : Nat) : Usage :=
  match f with
  | @CFunc.withBody _ _ _ _ _ body _ => activationUsage body n
  | .withParameters b _ => activationUsage b.term.expr n
  | @CFunc.withCall _ _ _ _ _ _ _ _ path => path.visit (fun call t m =>
    ∃ a, call.usage n a m ∧ t = a + 1)
  | @CFunc.withComputed _ _ _ _ _ source _ _ => fun t m =>
    ∃ a, source.usage n a m ∧ t = a + 1
  | @CFunc.withBinding _ _ _ _ b _ => b.usage n
  | @CFunc.withWriter d r => fun t m => ∃ a b,
    (((Native.Heap.WriteThrough.location d).assignment r.expr n).seq
      ((Native.Heap.WriteThrough.location d).usage n)) a b ∧ t = a + 1 ∧ m = b + 2
  | .withProcedure op _ | .withTraversal op _ => op.usage n
  | .withSteps body _ => body.usage Native.Static.Write.assignment Native.Static.Observe.expression n
  | @CFunc.measured _ _ _ _ _ _ _ body _ _ _ => body.usage n
  | @CFunc.leaf _ _ _ _ _ dt dm => fun t m => t ≤ dt n ∧ m ≤ dm n

theorem CFunc.return_usage {ts : List Type} {params : CVarScope ts} {α : Type} [IsCType α]
    (prototype : CFunctionType params false α) {body : CExpr (ScopedDraft ts) α}
    (b : CFunc.Body ts body) (n t m : Nat) :
    (mkFuncWithBody prototype b).usage n t m ↔
      ∃ a c, body.usage n a c ∧ t = a + 1 ∧ m = c + ts.length := Iff.rfl

theorem CFunc.usage_fits (f : CFunc) (n : Nat) :
    (f.usage n).Fits (f.declaredTime n) (f.declaredMem n) := by
  cases f with
  | @withBody _ _ _ _ _ body _ => exact activationUsage_fits body n
  | withParameters b _ => exact activationUsage_fits b.term.expr n
  | withCall body chain =>
    cases chain with
    | @push _ dt dm _ _ _ _ ref _ _ =>
      obtain ⟨⟨t,m,path⟩,fits⟩ := (body.callAt ref dt dm).usage_fits n
      refine ⟨⟨t+1,m,t,path,rfl⟩,?_⟩
      rintro _ _ ⟨_,actual,rfl⟩
      exact ⟨Nat.succ_le_succ (fits actual).1,(fits actual).2⟩
  | @withComputed _ _ _ _ _ e _ _ =>
    obtain ⟨⟨t,m,path⟩,fits⟩ := e.usage_fits n
    refine ⟨⟨t+1,m,t,path,rfl⟩,?_⟩
    rintro _ _ ⟨_,actual,rfl⟩
    exact ⟨Nat.succ_le_succ (fits actual).1,(fits actual).2⟩
  | withBinding b _ => exact b.usage_fits n
  | withWriter r => exact r.activation n
  | withProcedure _ proof => exact proof.usage_fits n
  | withTraversal op _ => exact op.usage_fits n
  | withSteps body _ => exact body.bounds Native.Static.Write.assignment Native.Static.Observe.expression n
  | measured _ body _ _ h => exact (body.usage_fits n).relax (h.1 n) (h.2 n)
  | leaf _ dt dm => exact ⟨⟨dt n,dm n,Nat.le_refl _,Nat.le_refl _⟩,fun h => h⟩

/-- The same input determines both the unique result and the selected
charge. Every activation pays for the return and the live parameters,
even when a branch of the expression is skipped. -/
theorem CFunc.Body.activation {ts : List Type} {params : CVarScope ts} {α : Type} [IsCType α]
    (prototype : CFunctionType params false α) {e : CExpr (ScopedDraft ts) α}
    (b : CFunc.Body ts e) (i : b.inputs) :
    let f := mkFuncWithBody prototype b
    (∀ x, b.Evaluates (b.bindings i) x ↔ x = b.value i) ∧
    ∃ w, ∀ n, b.pathCost (b.bindings i) n = Usage.exactCost w 0 ∧
      f.usage n (w+1) ts.length ∧ w+1 ≤ f.declaredTime n ∧ f.declaredMem n = ts.length := by
  intro f
  obtain ⟨w,exactPath⟩ := (b.computes i).exactPath
  refine ⟨b.evaluates_iff i,w,fun n => ?_⟩
  have path : b.pathCost (b.bindings i) n w 0 := by rw [exactPath]; exact ⟨rfl,rfl⟩
  have charge : f.usage n (w+1) ts.length :=
    ⟨_,_,b.pathCost_subset path,rfl,(Nat.zero_add _).symm⟩
  exact ⟨exactPath n,charge,((f.usage_fits n).2 charge).1,(b.constant n).2⟩

private theorem charge_arguments {k : Nat} (args : Fin k → Usage) (times cells : Fin k → Nat)
    (actual : ∀ i, args i (times i) (cells i)) {t m dt dm : Nat} (work : t ≤ dt) (space : m ≤ dm) :
    ((List.ofFn args).foldr Usage.seq (.call dt dm))
      ((List.ofFn times).sum + t + 1) ((List.ofFn cells).foldr Nat.max m) := by
  induction k with
  | zero =>
    simp only [List.ofFn_zero, List.sum_nil, List.foldr_nil, Nat.zero_add]
    exact ⟨t,m,1,0,⟨work,space⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩
  | succ k ih =>
    simp only [List.ofFn_succ,List.foldr_cons,List.sum_cons]
    have rest := ih (fun i => args i.succ) (fun i => times i.succ) (fun i => cells i.succ)
      (fun i => actual i.succ)
    exact ⟨_,_,_,_,actual 0,rest,by simp only [Nat.add_assoc],rfl⟩

variable {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (f : CFunc) (callee : CVarRef Γ (CFunctionType params false α)) (agrees : f.signature = CFunctionType params false α)
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i))
    {n k t m : Nat} {times cells : Fin ts.length → Nat}

/-- Reindex a call only when the actual argument size has both bounds
covered by the contract at the enclosing size. The dispatch is charged once. -/
theorem CFunc.invoke_at_size
    (actual : ∀ i, @CExpr.usage Γ _ (ts.get i) (params.witnessAt i) n (args i) (times i) (cells i))
    (body : f.usage k t m)
    (work : f.declaredTime k ≤ f.declaredTime n) (space : f.declaredMem k ≤ f.declaredMem n) :
    (f.invoke callee agrees args).usage n
      ((List.ofFn times).sum + t + 1) ((List.ofFn cells).foldr Nat.max m) := by
  obtain ⟨ht,hm⟩ := (f.usage_fits k).2 body
  exact charge_arguments
    (fun i => @CExpr.usage Γ _ (ts.get i) (params.witnessAt i) n (args i)) times cells actual
    (Nat.le_trans ht work) (Nat.le_trans hm space)

theorem CFunc.invoke_usage
    (actual : ∀ i, @CExpr.usage Γ _ (ts.get i) (params.witnessAt i) n (args i) (times i) (cells i))
    (body : f.usage n t m) :
    (f.invoke callee agrees args).usage n
      ((List.ofFn times).sum + t + 1) ((List.ofFn cells).foldr Nat.max m) :=
  f.invoke_at_size callee agrees args actual body (Nat.le_refl _) (Nat.le_refl _)

namespace CFunc.Body.Chain

variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{v} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}

theorem usage (path : body.Chain n dt dm (@cost)) {size w cells : Nat}
    (run : term.usage size w cells) :
    path.definition.usage size (w+1+2*n) cells := by
  induction path with
  | base => exact ⟨_,_,run,rfl,rfl⟩
  | @push depth t m _ prior _ _ ref _ _ ih =>
    have call := prior.definition.invoke_usage ref prior.signature (fun i => Fin.elim0 i)
      (times := fun _ => 0) (cells := fun _ => 0) (fun i => Fin.elim0 i) ih
    simp only [List.ofFn_zero,List.sum_nil,List.foldr_nil,Nat.zero_add] at call
    unfold CFunc.invoke at call
    rw [prior.contract.1,prior.contract.2.1] at call
    exact ⟨_,call,by omega⟩

theorem selectedPath (path : body.Chain n dt dm (@cost)) (i : body.inputs) :
    (∀ x, body.Evaluates (body.bindings i) x ↔ x = body.value i) ∧
    ∃ work, ∀ size, body.pathCost (body.bindings i) size = Usage.exactCost work 0 ∧
      path.definition.usage size (work+1+2*n) 0 ∧ work+1+2*n ≤ path.definition.declaredTime size ∧
      path.definition.declaredMem size = 0 := by
  obtain ⟨result,w,exactPath⟩ := body.activation (params := .nil) .mk i
  refine ⟨result,w,fun size => ?_⟩
  have selected : body.pathCost (body.bindings i) size w 0 := by
    rw [(exactPath size).1]
    exact ⟨rfl,rfl⟩
  have charged := path.usage (body.pathCost_subset selected)
  exact ⟨(exactPath size).1,charged,((path.definition.usage_fits size).2 charged).1,
    (path.costs size).2.trans (exactPath size).2.2.2⟩

end CFunc.Body.Chain

namespace CExpr.ComputesScalar
open Native.IntegerCall Clight Clight.IntegerModel Native.Resource

variable {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {k : IntKind} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}

set_option maxHeartbeats 1600000 in
theorem binary_parts {j d : IntKind} (op : BinaryInteger k j d)
    (a : CExpr (ScopedDraft globals) (IntegerDecl.fixed k).type)
    (b : CExpr (ScopedDraft globals) (IntegerDecl.fixed j).type) :
    exprCalls (op.source a b) = exprCalls a ++ exprCalls b ∧
    exprNested (op.source a b) = exprNested a ++ exprNested b ∧
    ∀ {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
      (calls : List Type → CallSite → R),
    let rates := {prices with invoke := calls}
    (op.source a b).operationCharges none rates =
      CResource.seqCombine (CResource.seqCombine (a.operationCharges none rates)
        (b.operationCharges none rates)) (localCharge prices (op.source a b)) := by
  cases op with
  | ring u _ | division u _ | bitwise u _ | shift u _ =>
    cases k <;> try contradiction
    all_goals cases u <;> exact ⟨rfl,rfl,fun _ _ => rfl⟩
  | compare u _ => cases u <;> exact ⟨rfl,rfl,fun _ _ => rfl⟩

/-- Both operands contribute all their call sites and their charges at
the current registry prices. Floating comparison never short-circuits. -/
theorem float_parts {fmt} (op : BinaryFloat fmt d)
    (a b : CExpr (ScopedDraft globals) (CFloatType fmt.size)) :
    exprCalls (op.source a b) = exprCalls a ++ exprCalls b ∧
    exprNested (op.source a b) = exprNested a ++ exprNested b ∧
    ∀ {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
      (calls : List Type → CallSite → R),
    let rates := {prices with invoke := calls}
    (op.source a b).operationCharges none rates =
      CResource.seqCombine (CResource.seqCombine (a.operationCharges none rates)
        (b.operationCharges none rates)) (localCharge prices (op.source a b)) := by
  cases op with
  | ring f | compare f => cases f <;> exact ⟨rfl,rfl,fun _ _ => rfl⟩
  | divide => exact ⟨rfl,rfl,fun _ _ => rfl⟩

theorem float_charges {fmt} (op : BinaryFloat fmt d)
    (l r : CExpr (ScopedDraft globals) (CFloatType fmt.size)) (n : Nat) :
    exprTimeFn (op.source l r) n = exprTimeFn l n + exprTimeFn r n + 1 ∧
    exprMemFn (op.source l r) n = max (exprMemFn l n) (exprMemFn r n) := by
  cases op with
  | ring f | compare f => cases f <;> exact ⟨rfl,rfl⟩
  | divide => exact ⟨rfl,rfl⟩

theorem unary_parts (op : UnaryIntOp) (wide : promoteInt k = k)
    (a : CExpr (ScopedDraft globals) (IntegerDecl.fixed k).type) :
    let node := IntegerTerm.unaryExpr op k wide a
    exprCalls node = exprCalls a ∧ exprNested node = exprNested a ∧
    (∀ n, exprTimeFn node n = exprTimeFn a n + 1 ∧ exprMemFn node n = exprMemFn a n ∧
      node.usage n = (a.usage n).seq .unit) ∧
    ∀ {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R)
      (calls : List Type → CallSite → R),
    let rates := {prices with invoke := calls}
    node.operationCharges none rates =
      CResource.seqCombine (a.operationCharges none rates) (localCharge prices node) := by
  cases k <;> try contradiction
  all_goals cases op <;> exact ⟨rfl,rfl,fun _ => ⟨rfl,rfl,rfl⟩,fun _ _ => rfl⟩

/-- A nested occurrence already belongs to the traversal that checks the
signature and price. A separate assumption that arguments are pure would
exclude calls nested in the actual argument. -/
theorem nested_call {Γ : Type u} [CContext Γ] {α : Type} [IsCType α]
    (a : CExpr Γ α) {slot : Nat} (found : slot ∈ exprNested a) :
    ∃ site ∈ exprCalls a, site.slot = slot := by
  induction a <;> simp only [exprNested,exprCalls,List.mem_append,List.not_mem_nil] at found ⊢
  case invoke =>
    obtain ⟨s,h,rfl⟩ := List.mem_map.mp found
    exact ⟨_,List.mem_cons_of_mem _ h,rfl⟩
  case binop l r | shift l r | ptrAdd l r | indexAt l r =>
    rcases found with one | two
    · obtain ⟨s,h,rfl⟩ := l one
      exact ⟨s,.inl h,rfl⟩
    · obtain ⟨s,h,rfl⟩ := r two
      exact ⟨s,.inr h,rfl⟩
  case tern g t f =>
    rcases found with (h|h)|h
    · obtain ⟨s,part,rfl⟩ := g h
      exact ⟨s,.inl (.inl part),rfl⟩
    · obtain ⟨s,part,rfl⟩ := t h
      exact ⟨s,.inl (.inr part),rfl⟩
    · obtain ⟨s,part,rfl⟩ := f h
      exact ⟨s,.inr part,rfl⟩
  all_goals first | contradiction | solve_by_elim

theorem fixed (proof : ComputesScalar ctx d x e) (size : Nat) :
    exprTimeFn e size = exprTimeFn e 0 ∧ exprMemFn e size = exprMemFn e 0 := by
  induction proof with
  | scalar a => exact ⟨(a.term.scalarCost size).1,(a.term.scalarCost size).2.1.trans (a.term.scalarCost 0).2.1.symm⟩
  | @call _ _ _ _ _ term body depth t m _ path _ _ _ _ _ =>
    have costs (s : Nat) : t s = CFunc.returnWork term s + 2 * depth ∧ m s = 0 := by
      exact ⟨(congrFun path.contract.1 s).symm.trans (path.costs s).1,
        (congrFun path.contract.2.1 s).symm.trans ((path.costs s).2.trans (body.constant s).2)⟩
    change 0 + t size + 1 = 0 + t 0 + 1 ∧ m size = m 0
    rw [(costs size).1,(costs 0).1,(body.constant size).1]
    exact ⟨rfl,(costs size).2.trans (costs 0).2.symm⟩
  | @stored _ _ _ _ _ _ _ _ term _ _ _ _ ih =>
    change 0 + (exprTimeFn term size + 1) + 1 = 0 + (exprTimeFn term 0 + 1) + 1 ∧ exprMemFn term size = exprMemFn term 0
    rw [ih.1]
    exact ⟨rfl,ih.2⟩
  | @apply _ _ _ _ _ decl ks _ _ a _ _ body _ callee _ _ _ ih =>
    have time : (fun j => exprTimeFn (a j) size) = (fun j => exprTimeFn (a j) 0) :=
      funext fun j => (ih j).1
    have mem : (fun j => exprMemFn (a j) size) = (fun j => exprMemFn (a j) 0) :=
      funext fun j => (ih j).2
    simp only [exprTimeFn,exprMemFn]
    rw [parameterTerms_map (decl := decl) (ks := ks) a (fun t => exprTimeFn t size),parameterTerms_map (decl := decl) (ks := ks) a (fun t => exprTimeFn t 0),
      parameterTerms_map (decl := decl) (ks := ks) a (fun t => exprMemFn t size),parameterTerms_map (decl := decl) (ks := ks) a (fun t => exprMemFn t 0)]
    have work : CFunc.returnWork body size = CFunc.returnWork body 0 :=
      congrArg Nat.succ (callee.cost size).1
    simp only [time,mem,work,CFunc.returnCells,
      (callee.cost size).2.1,(callee.cost 0).2.1,and_self]
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ⟨congrArg Nat.succ ih.1,ih.2⟩
  | unary op wide _ _ ih =>
    erw [((unary_parts op wide _).2.2.1 size).1,((unary_parts op wide _).2.2.1 0).1,
      ((unary_parts op wide _).2.2.1 size).2.1,((unary_parts op wide _).2.2.1 0).2.1,ih.1,ih.2]
    exact ⟨rfl,rfl⟩
  | floatBinary op _ _ l r =>
    erw [(float_charges op _ _ size).1,(float_charges op _ _ 0).1,
      (float_charges op _ _ size).2,(float_charges op _ _ 0).2,l.1,r.1,l.2,r.2]
    exact ⟨rfl,rfl⟩
  | binary op _ _ _ l r =>
    erw [(op.charges _ _ size).1,(op.charges _ _ 0).1,(op.charges _ _ size).2,(op.charges _ _ 0).2,l.1,r.1,l.2,r.2]
    exact ⟨rfl,rfl⟩
  | tern _ _ _ _ g t f =>
    simp only [exprTimeFn,exprMemFn]
    erw [g.1,t.1,f.1,g.2,t.2,f.2]
    exact ⟨rfl,rfl⟩
  | land _ _ l r | lor _ _ l r =>
    simp only [exprTimeFn,exprMemFn]
    erw [l.1,r.1,l.2,r.2]
    exact ⟨rfl,rfl⟩

private theorem binary_usage {j d : IntKind} (op : BinaryInteger k j d)
    {a : CExpr (ScopedDraft globals) (IntegerDecl.fixed k).type}
    {b : CExpr (ScopedDraft globals) (IntegerDecl.fixed j).type} {n u v m p}
    (l : a.usage n u m) (r : b.usage n v p) :
    (op.source a b).usage n (u+v+1) (max m p) := by
  cases op with
  | ring z _ | division z _ | bitwise z _ =>
    cases k <;> try contradiction
    all_goals cases z <;>
      exact ⟨_,_,_,_,⟨_,_,_,_,l,.inl r,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩
  | compare z _ =>
    cases z <;> exact ⟨_,_,_,_,⟨_,_,_,_,l,.inl r,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩
  | shift z _ =>
    cases k <;> try contradiction
    all_goals cases z <;> exact ⟨_,_,_,_,⟨_,_,_,_,l,r,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩

private theorem float_usage {fmt} (op : BinaryFloat fmt d)
    {a b : CExpr (ScopedDraft globals) (CFloatType fmt.size)} {n u v m p}
    (l : a.usage n u m) (r : b.usage n v p) :
    (op.source a b).usage n (u+v+1) (max m p) := by
  cases op
  case' ring f => cases f
  case' compare f => cases f
  all_goals exact ⟨_,_,_,_,⟨_,_,_,_,l,.inl r,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩

/-- Follow the selected branch of each called body. A direct chain adds
one return per activation and one dispatch per link, plus this invocation. -/
def pathCost {globals} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl} {x : I → d.Value} {e}
    (proof : ComputesScalar ctx d x e) (i : I) (size : Nat) : Usage :=
  match proof with
  | @ComputesScalar.scalar _ _ _ _d _ a => a.term.expr.usage size
  | @ComputesScalar.call _ _ _ _ _ _ body depth _ _ _ _ _kind _ input _ _ =>
    ((body.pathCost (body.bindings (input i)) size).seq (.exactCost (1+2*depth) 0)).seq .unit
  | @ComputesScalar.stored _ _ _ _ _ _ _d _ _ callee _ input _ => ((callee.pathCost (input i) size).seq .unit).seq .unit
  | @ComputesScalar.apply _ _ _ _ _ _ ks _kind _ _ _ _ body args _ _ _ _ =>
    (List.ofFn fun j => (args j).pathCost i size).foldr Usage.seq
      ((Usage.exactCost (exprTimeFn body 0 + 1) ks.length).seq .unit)
  | .toFloat _ a | .fromFloat _ a _ | .floatCast _ a | @ComputesScalar.floatNeg _ _ _ _fmt _ _ a | .floatNot a
  | @ComputesScalar.convert _ _ _ _ _ _ _kind a | @ComputesScalar.unary _ _ _ _k _ _ _ _op _ a _ => (a.pathCost i size).seq .unit
  | @ComputesScalar.binary _ _ _ _ _ _dst _ _ _ _ _ _ l r _
  | @ComputesScalar.floatBinary _ _ _ _ _dst _ _ _ _ _ l r => ((l.pathCost i size).seq (r.pathCost i size)).seq .unit
  | @ComputesScalar.tern _ _ _ _ _kind x _ _ _ _ _ g t f _ =>
    (g.pathCost i size).seq
      ((if h : x i = 0 then f.pathCost ⟨i,h⟩ size else t.pathCost ⟨i,h⟩ size).seq .unit)
  | @ComputesScalar.land _ _ _ _ x _ _ _ l r =>
    if h : x i = 0 then (l.pathCost i size).seq .unit
    else ((l.pathCost i size).seq (r.pathCost ⟨i,h⟩ size)).seq .unit
  | @ComputesScalar.lor _ _ _ _ x _ _ _ l r =>
    if h : x i = 0 then ((l.pathCost i size).seq (r.pathCost ⟨i,h⟩ size)).seq .unit
    else (l.pathCost i size).seq .unit

private theorem selectedArgs {n : Nat} (paths uses : Fin n → Nat → Usage)
    (tail envelope : Nat → Usage)
    (each : ∀ j, ∃ w m, ∀ size, paths j size = Usage.exactCost w m ∧ uses j size w m)
    (last : ∃ w m, ∀ size, tail size = Usage.exactCost w m ∧ envelope size w m) :
    ∃ w m, ∀ size, (List.ofFn fun j => paths j size).foldr Usage.seq (tail size) = Usage.exactCost w m ∧
      (List.ofFn fun j => uses j size).foldr Usage.seq (envelope size) w m := by
  induction n with
  | zero => exact last
  | succ n ih =>
    obtain ⟨w,m,head⟩ := each 0
    obtain ⟨v,p,rest⟩ := ih (fun j => paths j.succ) (fun j => uses j.succ) (fun j => each j.succ)
    refine ⟨w+v,max m p,fun s => ?_⟩
    simp only [List.ofFn_succ,List.foldr_cons]
    rw [(head s).1,(rest s).1,Usage.seq_exact]
    exact ⟨rfl,_,_,_,_,(head s).2,(rest s).2,rfl,rfl⟩

theorem selectedPath (proof : ComputesScalar ctx d x e) (i : I) :
    ∃ work cells, ∀ size, proof.pathCost i size = Usage.exactCost work cells ∧ e.usage size work cells := by
  induction proof with
  | scalar a =>
    refine ⟨_,0,fun n => ⟨a.term.scalarCost.exact n,?_⟩⟩
    erw [a.term.scalarCost.exact n]
    exact ⟨rfl,rfl⟩
  | @call _ _ _ _ _ _ body depth t m _ path _ _ input _ _ =>
    obtain ⟨_,w,selected⟩ := path.selectedPath (input i)
    refine ⟨w+1+2*depth+1,0,fun size => ?_⟩
    obtain ⟨eq,run,bound,mem⟩ := selected size
    rw [path.contract.1] at bound
    rw [path.contract.2.1] at mem
    refine ⟨?_,w+1+2*depth,0,1,0,⟨bound,Nat.zero_le _⟩,⟨rfl,rfl⟩,rfl,rfl⟩
    change ((body.pathCost _ _).seq _).seq _ = _
    rw [eq,Usage.unit,Usage.seq_exact,Usage.seq_exact,← Nat.add_assoc]
    rfl
  | @stored _ _ _ _ _ _ _ _ term _ _ input _ ih =>
    obtain ⟨w,cells,selected⟩ := ih (input i)
    refine ⟨w+1+1,cells,fun n => ?_⟩
    obtain ⟨eq,run⟩ := selected n
    have bound : w + 1 ≤ CFunc.returnWork term n := Nat.succ_le_succ (((term.usage_fits n).2 run).1)
    refine ⟨?_,w+1,cells,1,0,⟨bound,((term.usage_fits n).2 run).2⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩
    rw [pathCost,eq,Usage.unit,Usage.seq_exact,Usage.seq_exact]
    simp only [Nat.max_zero] <;> rfl
  | @apply _ _ _ _ _ decl ks _ _ a _ _ body args callee _ _ _ ih =>
    let t := body
    obtain ⟨w,m,selected⟩ := selectedArgs (fun j => (args j).pathCost i) (fun j => (a j).usage)
      (fun _ => (Usage.exactCost (exprTimeFn t 0 + 1) ks.length).seq .unit)
      (fun n => Usage.call (CFunc.returnWork t n) (CFunc.returnCells t n)) (fun j => ih j i)
      (by
        refine ⟨exprTimeFn t 0+1+1,ks.length,fun n => ⟨?_,_,ks.length,1,0,
          ⟨Nat.le_of_eq (congrArg Nat.succ (callee.cost n).1.symm),?_⟩,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩⟩
        · rw [Usage.unit,Usage.seq_exact,Nat.max_zero]
        · simp [CFunc.returnCells,t,(callee.cost n).2.1])
    refine ⟨w,m,fun n => ⟨(selected n).1,?_⟩⟩
    rw [usage,parameterTerms_map (decl := decl) (ks := ks) a (fun t => t.usage n)]
    exact (selected n).2
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih | unary _ _ _ _ ih =>
    obtain ⟨w,cells,selected⟩ := ih i
    refine ⟨w+1,cells,fun size => ?_⟩
    obtain ⟨eq,run⟩ := selected size
    refine ⟨?_,?_⟩
    · change (Usage.seq _ .unit) = _
      rw [eq,Usage.unit,Usage.seq_exact]
      simp only [Nat.max_zero] <;> rfl
    · first
      | exact ⟨w,cells,1,0,run,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩
      | erw [((unary_parts _ _ _).2.2.1 size).2.2]
        exact ⟨w,cells,1,0,run,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩
  | binary op _ _ _ ihL ihR | floatBinary op _ _ ihL ihR =>
    obtain ⟨u,p,left⟩ := ihL i
    obtain ⟨v,q,right⟩ := ihR i
    refine ⟨u+v+1,max p q,fun n => ⟨?_,by
      first | exact binary_usage op (left n).2 (right n).2 | exact float_usage op (left n).2 (right n).2⟩⟩
    change (Usage.seq (Usage.seq _ _) .unit) = _
    have l := (left n).1
    have r := (right n).1
    rw [l,r,Usage.unit,Usage.seq_exact,Usage.seq_exact]
    simp only [Nat.max_zero] <;> rfl
  | @tern _ _ _ _ _ x _ _ _ _ _ _ _ _ _ guard yes no =>
    obtain ⟨u,p,test⟩ := guard i
    by_cases h : x i = 0
    · obtain ⟨v,q,arm⟩ := no ⟨i,h⟩
      refine ⟨u+(v+1),max p q,fun n => ⟨?_,u,p,v+1,q,(test n).2,
        ⟨v,q,1,0,.inr (arm n).2,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩,rfl,rfl⟩⟩
      rw [pathCost,dite_eq_left h,(test n).1,(arm n).1,Usage.unit,Usage.seq_exact,Usage.seq_exact]
      simp only [Nat.max_zero] <;> rfl
    · obtain ⟨v,q,arm⟩ := yes ⟨i,h⟩
      refine ⟨u+(v+1),max p q,fun n => ⟨?_,u,p,v+1,q,(test n).2,
        ⟨v,q,1,0,.inl (arm n).2,⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩,rfl,rfl⟩⟩
      rw [pathCost,dite_eq_right h,(test n).1,(arm n).1,Usage.unit,Usage.seq_exact,Usage.seq_exact]
      simp only [Nat.max_zero] <;> rfl
  | @land _ _ _ _ x _ _ _ _ _ l r | @lor _ _ _ _ x _ _ _ _ _ l r =>
    obtain ⟨u,p,left⟩ := l i
    by_cases h : x i = 0
    all_goals
      first
      | obtain ⟨v,q,right⟩ := r ⟨i,h⟩
        refine ⟨u+v+1,max p q,fun n => ⟨?_,_,max p q,1,0,⟨u,p,v,q,(left n).2,.inl (right n).2,rfl,rfl⟩,
          ⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩⟩
        rw [pathCost]
        first | rw [dite_eq_left h] | rw [dite_eq_right h]
        rw [(left n).1,(right n).1,Usage.unit,Usage.seq_exact,Usage.seq_exact]
        simp only [Nat.max_zero] <;> rfl
      | refine ⟨u+1,p,fun n => ⟨?_,_,p,1,0,⟨u,p,0,0,(left n).2,.inr ⟨rfl,rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩,
          ⟨rfl,rfl⟩,rfl,(Nat.max_zero _).symm⟩⟩
        rw [pathCost]
        first | rw [dite_eq_left h] | rw [dite_eq_right h]
        rw [(left n).1,Usage.unit,Usage.seq_exact]
        simp only [Nat.max_zero] <;> rfl

theorem Prepared.activation {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) (i : I) :
    let f := CFunc.withComputed proof ready
    ∃ work cells, ∀ n, proof.pathCost i n = Usage.exactCost work cells ∧ f.usage n (work+1) cells ∧
      work+1 ≤ f.declaredTime n ∧ cells ≤ f.declaredMem n := by
  intro f
  obtain ⟨w,cells,selected⟩ := proof.selectedPath i
  refine ⟨w,cells,fun n => ?_⟩
  have used : f.usage n (w+1) cells := ⟨w,(selected n).2,rfl⟩
  exact ⟨(selected n).1,used,(f.usage_fits n).2 used⟩

/-- Include the return when using the cost of one selected path. -/
theorem Prepared.usage_of_path {proof : ComputesScalar ctx d x e} (ready : proof.Prepared)
    (i : I) {n work cells : Nat} (chosen : proof.pathCost i n work cells) :
    (CFunc.withComputed proof ready).usage n (work+1) cells := by
  obtain ⟨w,m,run⟩ := ready.activation i
  rw [(run n).1] at chosen
  rw [show work = w from chosen.1,show cells = m from chosen.2]
  exact (run n).2.1

theorem Prepared.constant {proof : ComputesScalar ctx d x e} (ready : proof.Prepared) :
    let f := CFunc.withComputed proof ready
    SourceRequirement.time TimeComplexity_O1 ⟨f.declaredTime⟩ ⟨f.declaredMem⟩ ∧
    SourceRequirement.memory MemoryComplexity_O1 ⟨f.declaredTime⟩ ⟨f.declaredMem⟩ :=
  ⟨constant_work _ _ (fun n => Nat.le_of_eq (congrArg Nat.succ (proof.fixed n).1)),
    constant_cells _ _ (fun n => Nat.le_of_eq (proof.fixed n).2)⟩

end CExpr.ComputesScalar

end LeanC

import LeanC.ExprUsage
import LeanC.Func

namespace LeanC
open CExpr

/-- During an executable return the parameter cells remain live for the
whole expression. A measured entry describes only the paths of its expression.
An external entry permits any cost within its explicit contract. -/
def CFunc.usage (f : CFunc) (n : Nat) : Usage :=
  match f with
  | @CFunc.withBody _ _ ts _ _ body _ => fun t m =>
    ∃ a b, body.usage n a b ∧ t = a + 1 ∧ m = b + ts.length
  | @CFunc.withCall _ _ _ body _ _ ref _ _ => fun t m =>
    ∃ a, (body.callAt ref).usage n a m ∧ t = a + 1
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
  | @withBody _ _ ts _ _ body _ =>
    obtain ⟨⟨t,m,path⟩,fits⟩ := body.usage_fits n
    refine ⟨⟨t+1,m+ts.length,t,m,path,rfl,rfl⟩,?_⟩
    rintro _ _ ⟨_,_,actual,rfl,rfl⟩
    exact ⟨Nat.succ_le_succ (fits actual).1,Nat.add_le_add_right (fits actual).2 _⟩
  | withCall body _ ref _ _ =>
    obtain ⟨⟨t,m,path⟩,fits⟩ := (body.callAt ref).usage_fits n
    refine ⟨⟨t+1,m,t,path,rfl⟩,?_⟩
    rintro _ _ ⟨_,actual,rfl⟩
    exact ⟨Nat.succ_le_succ (fits actual).1,(fits actual).2⟩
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

end LeanC

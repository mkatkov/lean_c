import LeanC.ExprUsage
import LeanC.Func

namespace LeanC
open CExpr

/-- For a measured function, use a path through the stored body.
An external function remains an explicit contract assumption. -/
def CFunc.usage (f : CFunc) (n : Nat) : Usage :=
  match f with
  | @CFunc.withBody _ _ _ _ _ body _ => body.usage n
  | @CFunc.measured _ _ _ _ _ _ _ body _ _ _ => body.usage n
  | @CFunc.leaf _ _ _ _ _ dt dm => fun t m => t ≤ dt n ∧ m ≤ dm n

theorem CFunc.usage_fits (f : CFunc) (n : Nat) :
    (f.usage n).Fits (f.bodyTime n) (f.bodyMem n) := by
  cases f with
  | @withBody _ _ _ _ _ body _ => exact body.usage_fits n
  | measured _ body => exact body.usage_fits n
  | leaf _ dt dm => exact ⟨⟨dt n,dm n,Nat.le_refl _,Nat.le_refl _⟩,fun h => h⟩

theorem CFunc.declared_fits (f : CFunc) (n : Nat) :
    (f.usage n).Fits (f.declaredTime n) (f.declaredMem n) :=
  (f.usage_fits n).relax (f.bodyLeDeclared.1 n) (f.bodyLeDeclared.2 n)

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
    (work : f.bodyTime k ≤ f.declaredTime n) (space : f.bodyMem k ≤ f.declaredMem n) :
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
  f.invoke_at_size callee agrees args actual body (f.bodyLeDeclared.1 n) (f.bodyLeDeclared.2 n)

end LeanC

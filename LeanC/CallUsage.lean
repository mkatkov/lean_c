import LeanC.ExprUsage
import LeanC.Func

namespace LeanC
open CExpr

/-- Check the expression in the original context and the complete return
in that same context. The parameters stay live until the return. -/
def ScopedDraft.forReturn {ts : List Type} (ctx : ScopedDraft ts) :=
  ctx.requiring (fun t m => ctx.requiresCost (returnTime t) ⟨fun n => m.val n + ts.length⟩)

theorem CExpr.ResourceProof.return_iff {ts : List Type} {α : Type} [IsCType α]
    (ctx : ScopedDraft ts) (body : CExpr (ScopedDraft ts) α) :
    ResourceProof ctx.forReturn body ↔ ResourceProof ctx body ∧
      ctx.requiresCost ⟨CFunc.returnWork body⟩ ⟨CFunc.returnCells body⟩ := by
  constructor
  · intro h
    obtain ⟨base,full⟩ := (ScopedDraft.admits_iff _ _).mp h.accepted
    exact ⟨.derive ((ScopedDraft.admits_iff _ _).mpr base),full⟩
  · rintro ⟨h,full⟩
    exact .derive ((ScopedDraft.admits_iff _ _).mpr ⟨(ScopedDraft.admits_iff _ _).mp h.accepted,full⟩)

/-- During an executable return the parameter cells remain live for the
whole expression. A measured entry describes only the paths of its expression.
An external entry permits any cost within its explicit contract. -/
def CFunc.usage (f : CFunc) (n : Nat) : Usage :=
  match f with
  | @CFunc.withBody _ _ ts _ _ body _ => fun t m =>
    ∃ a b, body.usage n a b ∧ t = a + 1 ∧ m = b + ts.length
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
  | withSteps body _ => exact body.bounds Native.Static.Write.assignment Native.Static.Observe.expression n
  | measured _ body _ _ h => exact (body.usage_fits n).relax (h.1 n) (h.2 n)
  | leaf _ dt dm => exact ⟨⟨dt n,dm n,Nat.le_refl _,Nat.le_refl _⟩,fun h => h⟩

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

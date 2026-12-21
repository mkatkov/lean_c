import LeanC.Contract.Join
import LeanC.ControlConstruction

/-! Apply the shared composition rule to integer guards. -/
namespace LeanC.Contracts.Composition
section Guarded
open LeanC.Native LeanC.Clight LeanC.Clight.IntegerModel

variable {scope : List Type} {sz : CIntSize} {sg : Bool}
    {e : CExpr (ScopedDraft scope) (CIntType sz sg)}

/-- For pure controls, take all evaluations on the stipulated domain. -/
def source (p : Control e) (c : Spec Unit IntegerBindings Empty) :
    Runs Unit IntegerBindings Empty :=
  fun r => ∃ s z n, c.requires () s ∧ Control.EvalIn s p z n ∧ r = ⟨(),s,z,s,[]⟩

end Guarded
end LeanC.Contracts.Composition

namespace LeanC
open Native Clight Contracts Contracts.Composition

/-- A standalone conditional has an inhabited domain. Its arms may be
unreachable. Each operand is checked on its own required inputs. -/
structure CExpr.VerifiedControl {scope : List Type} {sz : CIntSize} {sg : Bool}
    {e : CExpr (ScopedDraft scope) (CIntType sz sg)}
    (ctx : ScopedDraft scope) (c : Composition.Spec Unit IntegerBindings Empty)
    (p : Control e) : Prop where
  domain : ∃ s, c.requires () s
  checked : CContext.Satisfies ctx c writes (source p c) (e.resource CExpr.work)
    (e.resource CExpr.scratch) (e.operationCharges none)

namespace Contracts.Composition
open LeanC.Clight.IntegerModel

variable {I : Type} {scope : List Type} {sz : CIntSize} {sg : Bool}
    {e : CExpr (ScopedDraft scope) (CIntType sz sg)}

def choose (x : Int) := decide (x ≠ 0)

def select (g t f : Spec Unit IntegerBindings Empty)
    (extra : List (Clause Unit Int IntegerBindings (List Empty))) :=
  combined pass g (fun x => if choose x then t else f)
    (fun n => max (t.time n) (f.time n) + 1) (fun n => max (t.memory n) (f.memory n)) extra

/-- Require the source constructor's admission of the complete operation,
including every installed resource. Only the selected arm's entry
condition needs to follow from a particular guard result. -/
theorem guarded {gs gb} {g : CExpr (ScopedDraft scope) (CIntType gs gb)}
    {l r : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {q : Control l} {u : Control r}
    {a b c : Spec Unit IntegerBindings Empty}
    (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg)
    {ctx : ScopedDraft scope} (paid : CExpr.ResourceProof ctx (.tern g l r))
    (domain : ∃ s, a.requires () s)
    (test : Holds a writes (source p a) (g.resource CExpr.work) (g.resource CExpr.scratch))
    (yes : Holds b writes (source q b) (l.resource CExpr.work) (l.resource CExpr.scratch))
    (no : Holds c writes (source u c) (r.resource CExpr.work) (r.resource CExpr.scratch))
    (next : ∀ i s x m, a.requires i s → a.ensures i s x m →
      (if choose x then b else c).requires i m)
    {extra : List (Clause Unit Int IntegerBindings (List Empty))}
    (laws : ∀ e ∈ extra, Stable pass e ∧ e ∈ a.extensions ∧ e ∈ b.extensions ∧ e ∈ c.extensions) :
    CExpr.VerifiedControl ctx (select a b c extra) (.tern p q u wide) := by
  let second := fun k : Bool => if k then b else c
  let runs := fun k : Bool => if k then source q b else source u c
  let work := fun k : Bool => if k then l.resource CExpr.work else r.resource CExpr.work
  let scratch := fun k : Bool => if k then l.resource CExpr.scratch else r.resource CExpr.scratch
  have branches : ∀ k, Holds (second k) writes (runs k) (work k) (scratch k) := by
    intro k; cases k
    · exact no
    · exact yes
  have core := compose (extra := extra) choose pass true (by intro h; contradiction) test branches next
    (fun _ _ _ _ _ _ _ _ _ => ⟨_,rfl⟩) (by
      intro e here
      obtain ⟨law,guard,t,f⟩ := laws e here
      refine ⟨law,guard,?_⟩
      intro k; cases k
      · exact f
      · exact t)
  refine ⟨domain,CContext.satisfies_expr_iff.mpr ⟨paid,?_⟩⟩
  suffices same : source (.tern p q u wide) (select a b c extra) =
      join pass (source p a) (fun x => runs (choose x)) by
    rw [same]
    exact core
  funext w
  apply propext
  constructor
  · rintro ⟨s,z,n,pre,eval,rfl⟩
    obtain ⟨x,i,j,left,arm,_⟩ := (Control.eval_iff _ _ _ _).mp eval
    have lhs : source p a ⟨(),s,x,s,[]⟩ := ⟨_,_,_,pre,left,rfl⟩
    have entry := next () s x s pre (test.ensures _ lhs)
    refine ⟨_,⟨(),s,z,s,[]⟩,z,lhs,?_,rfl,rfl,rfl,rfl⟩
    by_cases h : x = 0
    · simp only [h,choose,ne_eq,not_true_eq_false,decide_false,Bool.false_eq_true,
        ite_false,runs,ite_true] at entry arm ⊢
      exact ⟨s,z,j,entry,arm,rfl⟩
    · simp only [choose,decide_eq_true h,ite_true,ite_eq_right h,runs] at entry arm ⊢
      exact ⟨s,z,j,entry,arm,rfl⟩
  · rintro ⟨_,v,z,⟨s,x,n,pre,left,rfl⟩,right,_,mid,eq,rfl⟩
    have value : v.result = z := Option.some.inj eq
    subst z
    change runs (choose x) v at right
    by_cases h : x = 0
    · subst x
      change source u c v at right
      obtain ⟨_,_,_,_,chosen,rfl⟩ := right
      cases mid
      exact ⟨_,_,_,pre,.no left chosen,rfl⟩
    · simp only [choose,decide_eq_true h,runs,ite_true] at right
      obtain ⟨_,_,_,_,chosen,rfl⟩ := right
      cases mid
      exact ⟨_,_,_,pre,.yes left h chosen,rfl⟩

/-- On every input with a precondition, recover the existing prepared
source judgment if the promised postcondition specifies a value. -/
theorem prepare {p : Control e} {c : Spec Unit IntegerBindings Empty}
    {ctx : ScopedDraft scope}
    (verified : CExpr.VerifiedControl ctx c p)
    (env : I → IntegerBindings) [Nonempty I] (value : I → Int)
    (pre : ∀ i, c.requires () (env i))
    (post : ∀ i z t, c.ensures () (env i) z t → z = value i) :
    Control.Prepared ctx p env value := by
  obtain ⟨paid,h⟩ := CContext.satisfies_expr_iff.mp verified.checked
  refine p.prepare ctx (fun i => ?_) paid
  obtain ⟨_,⟨s,z,n,ok,eval,rfl⟩,_,eq⟩ := h.covers _ _ (pre i)
  change s = env i at eq
  subst s
  have known := h.ensures ⟨(),env i,z,env i,[]⟩ ⟨_,_,_,ok,eval,rfl⟩
  exact ⟨n,(post i z _ known) ▸ eval⟩

end Contracts.Composition
end LeanC

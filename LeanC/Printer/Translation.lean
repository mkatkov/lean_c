import LeanC.Printer.Signed
import CompCert4Lean.Cfrontend.SimplExpr

/-! Typed C to Clight for the closed signed fragment. The front end may
expand a negative literal into arithmetic and inserts a skip before return. -/
namespace LeanC.Printer
open LeanC.Native
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Relate the original Clight tree to the typed C tree with the same
operators and casts. Literal spelling is fixed by the signed grammar. -/
inductive Rendered : expr → Csyntax.expr → Int → Prop
  | literal {z : Int} (fits : Fits z) : Rendered (integerLiteral .s32 z) (typedLiteral z) z
  | add {a b u v x y} (l : Rendered a u x) (r : Rendered b v y) (fits : Fits (x+y)) :
      Rendered (.Ebinop .Oadd a b (intType .s32)) (.Ebinop .Oadd u v (intType .s32)) (x+y)
  | cast {a u x} (arg : Rendered a u x) :
      Rendered (.Ecast a (intType .s32)) (.Ecast u (intType .s32)) x

private def Value (a : expr) (z : Int) :=
  Fits z ∧ typeof a = intType .s32 ∧
    ∀ ge e le m, ExactValue ge e le m a (represent z)

variable {a b : expr} {u : Csyntax.expr} {x y z : Int}

private theorem Value.literal (fits : Fits z) : Value (integerLiteral .s32 z) z :=
  ⟨fits,rfl,fun _ _ _ _ => literal_exact _ _⟩

private theorem Value.neg (h : Value a x) (fits : Fits (-x)) :
    Value (.Eunop .Oneg a (intType .s32)) (-x) := by
  refine ⟨fits,rfl,fun _ _ _ m => unary_exact _ (h.2.2 _ _ _ _) ?_⟩
  rw [h.2.1]
  exact unary_correct .signedInt _ m

private theorem Value.binary (op : LeanC.Clight.Model.Op) (l : Value a x) (r : Value b y)
    (fits : Fits z) (ok : LeanC.Clight.Model.applyOp op x y = some z) :
    Value (.Ebinop (targetOp op) a b (intType .s32)) z := by
  have rule := fun ce m => binary_correct ce m op .signedInt .signedInt l.1 r.1 ok
  refine ⟨fits,rfl,fun ge _ _ m =>
    binary_exact _ (l.2.2 _ _ _ _) (r.2.2 _ _ _ _) ?_⟩
  rw [l.2.1,r.2.1]
  exact (rule ge.genv_cenv m).2

private theorem Value.add (l : Value a x) (r : Value b y) (fits : Fits (x+y)) :
    Value (.Ebinop .Oadd a b (intType .s32)) (x+y) := by
  apply Value.binary .plusOp l r fits
  change LeanC.Clight.Model.checked (x+y) = some (x+y)
  rw [LeanC.Clight.Model.checked_eq]
  exact ite_eq_left (decide_eq_true fits)

private theorem Value.cast (h : Value a x) : Value (.Ecast a (intType .s32)) x := by
  refine ⟨h.1,rfl,fun _ _ _ m => cast_exact _ (h.2.2 _ _ _ _) ?_⟩
  rw [h.2.1]
  rfl

theorem Signed.exact (h : Signed a z) :
    typeof a = intType .s32 ∧ ∀ ge e le m, ExactValue ge e le m a (represent z) := by
  suffices Value a z from this.2
  induction h with
  | literal fits => exact .literal fits
  | add _ _ fits l r => exact l.add r fits
  | cast _ arg => exact arg.cast

private def Translates (u : Csyntax.expr) (a : expr) :=
  ∀ ce, SimplExpr.transl_expr ce .For_val u = SimplExpr.ret ([],a)

/-- Minus is applied only to a representable token. The lower endpoint
uses two defined operations, both with signed 32-bit results. -/
private theorem translateLiteral (fits : Fits z) :
    ∃ b, Translates (typedLiteral z) b ∧ Value b z := by
  simp only [typedLiteral]
  split
  · subst z
    have largest : Value (integerLiteral .s32 2147483647) 2147483647 := .literal (by decide)
    have smallest := Value.binary (z := -2147483648) .minusOp (largest.neg (by decide))
      (Value.literal (z := 1) (by decide)) fits rfl
    exact ⟨_,fun _ => rfl,smallest⟩
  split
  · have positive : Fits (-z) := by unfold Fits at *; omega
    have neg := (Value.literal positive).neg (by rwa [Int.neg_neg])
    rw [Int.neg_neg] at neg
    exact ⟨_,fun _ => rfl,neg⟩
  · exact ⟨_,fun _ => rfl,Value.literal fits⟩

private theorem translate (h : Rendered a u z) :
    ∃ b, Translates u b ∧ Value b z := by
  induction h with
  | literal fits => exact translateLiteral fits
  | add _ _ fits ih1 ih2 =>
    obtain ⟨x,left,l⟩ := ih1
    obtain ⟨y,right,r⟩ := ih2
    refine ⟨_,?_,l.add r fits⟩
    intro ce
    rw [SimplExpr.transl_expr,left ce,right ce]
    rfl
  | cast _ ih =>
    obtain ⟨x,arg,v⟩ := ih
    refine ⟨_,?_,v.cast⟩
    intro ce
    rw [SimplExpr.transl_expr,arg ce]
    rfl

/-- SimplExpr emits no preliminary statements or temporary variables.
Every evaluation of the recovered expression gives the signed value. -/
theorem Rendered.translation (h : Rendered a u z) :
    ∃ b, (∀ ce, SimplExpr.transl_expr ce .For_val u = SimplExpr.ret ([],b)) ∧
      typeof b = intType .s32 ∧ ∀ ge e le m, ExactValue ge e le m b (represent z) := by
  obtain ⟨b,tr,val⟩ := translate h
  exact ⟨b,tr,val.2⟩

/-- The additional sequence and skip are present even for a literal.
Consequently the translated return cannot inherit a two-transition cap. -/
theorem Rendered.return_shape (h : Rendered a u z) :
    ∃ b, (∀ ce, SimplExpr.transl_stmt ce (.Sreturn (some u)) =
      SimplExpr.ret (.Ssequence .Sskip (.Sreturn (some b)))) ∧
      typeof b = intType .s32 ∧ ∀ ge e le m, ExactValue ge e le m b (represent z) := by
  obtain ⟨b,tr,correct⟩ := h.translation
  refine ⟨b,?_,correct⟩
  intro ce
  rw [SimplExpr.transl_stmt,SimplExpr.transl_expression,tr ce]
  rfl

end LeanC.Printer

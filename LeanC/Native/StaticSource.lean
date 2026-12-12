import LeanC.Clight.StaticLiterals

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

variable {Γ : Type u} [CContext Γ] {α : Type} [IsCType α]

/-- Retain the literal's actual bytes or vector and its existing proof.
The C integer size and sign select the table element representation. -/
def unpack (l : CLiteral α) (accepted : litFitsType l = true) : Option StaticLiteral :=
  match l with
  | .strLit text _ => some (.string text)
  | .tableLit sz sign n elems _ => some (.table (.ofCType sz sign) elems (by
      cases sz <;> cases sign <;> exact accepted))
  | _ => none

def resolve : CExpr Γ α → Option StaticLiteral
  | .lit l ok => unpack l ok
  | _ => none

theorem literal_type {l : CLiteral α} {ok : litFitsType l = true} {s : StaticLiteral}
    (h : unpack l ok = some s) : α = s.type := by
  cases l with
  | strLit text eq => cases h; exact eq
  | tableLit sz sign n elems eq => cases h; cases sz <;> cases sign <;> exact eq
  | _ => cases h

theorem resolve_type {a : CExpr Γ α} {s : StaticLiteral} (h : resolve a = some s) : α = s.type := by
  cases a with
  | lit l ok => exact literal_type (l := l) (ok := ok) h
  | _ => cases h

/-- For a hand-written CExpr the only numeric check beyond its existing
literal acceptance proof is that the total extent fits the target. -/
def fromExpr (a : CExpr Γ α) (present : (resolve a).isSome := by rfl)
    (fits : let s := (resolve a).get present
            fitsStatic (literalKind s.form) s.values = true := by decide) :
    { lit : CheckedStaticLiteral // resolve a = some lit.source } :=
  ⟨⟨_,fits⟩, (Option.some_get present).symm⟩

/-- Require the result type and index range to agree with this particular
literal. The index constructor itself only carries a type equality. -/
def Selects (s : StaticLiteral) (i : Fin s.count) {β : Type} [IsCType β] : CExpr Γ β → Prop
  | @CExpr.index _ _ _ β n _ _ _ base _ j =>
    resolve base = some s ∧ β = s.element.type ∧ n = s.count ∧ j.val = i.val
  | _ => False

theorem selects_type {s : StaticLiteral} {i : Fin s.count} {a : CExpr Γ α}
    (h : Selects s i a) : α = s.element.type := by
  cases a with
  | index => exact h.2.1
  | _ => contradiction

theorem resolve_original (lit : CheckedStaticLiteral) (Γ : Type u) [CContext Γ] :
    resolve (lit.expr Γ) = some lit.source := by
  obtain ⟨s, fits⟩ := lit
  cases s with
  | string => rfl
  | table k => cases k <;> rfl

theorem selects_original (lit : CheckedStaticLiteral) (Γ : Type u) [CContext Γ] (i : Fin lit.source.count) :
    Selects lit.source i (lit.indexExpr Γ i) :=
  ⟨resolve_original _ _, rfl, rfl, rfl⟩

def element (s : StaticLiteral) (i : Fin s.count) : Int :=
  s.values[i.val]'(by rw [s.values_length]; exact i.isLt)

theorem element_at (s : StaticLiteral) (i : Fin s.count) : s.values[i.val]? = some (element s i) :=
  List.getElem?_eq_getElem _

end LeanC.Native.Static

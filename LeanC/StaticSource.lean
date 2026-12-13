import LeanC.OperationSequence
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

theorem kind (s : StaticLiteral) : literalKind s.form = s.element.kind := by cases s <;> rfl

theorem values_range (s : StaticLiteral) : ∀ z ∈ s.values, InRange (literalKind s.form) z := by
  have h := s.payload_range
  unfold StaticLiteral.values
  generalize s.form = form at *
  cases form with
  | tableStorage k => exact h
  | stringStorage =>
    intro z hz
    rcases List.mem_append.mp hz with mem | last
    · exact h z mem
    · cases List.mem_singleton.mp last
      exact ⟨by decide, by decide⟩

variable {s : StaticLiteral} {base : CExpr Γ α} {x z : Int}

/-- The source uses the signed mathematical result of the subexpression.
A negative index fails even if its unsigned conversion would be in range. -/
def lookup (s : StaticLiteral) (x : Int) : Option Int :=
  (boundedIndex? s.count x).map (element s)

theorem lookup_domain (s : StaticLiteral) (x : Int) :
    (lookup s x).isSome ↔ 0 ≤ x ∧ x < (s.count : Int) := by
  rw [lookup, Option.isSome_map]
  exact boundedIndex?_domain _ _

theorem lookup_iff : lookup s x = some z ↔
    ∃ i : Fin s.count, x = (i.val : Int) ∧ element s i = z := by
  rw [lookup, Option.map_eq_some_iff]
  simp only [boundedIndex?_some]

theorem lookup_range (read : lookup s x = some z) : InRange s.element.kind z := by
  obtain ⟨i, _, rfl⟩ := lookup_iff.mp read
  rw [← kind]
  exact values_range _ _ (List.mem_of_getElem? (element_at s i))

/-- The computed source index selects the same existing static element
as the corresponding constant index after evaluation. -/
theorem lookup_selects (same : resolve base = some s) (read : lookup s x = some z) :
    ∃ i : Fin s.count, x = (i.val : Int) ∧ element s i = z ∧
      Selects s i (.index base ((resolve_type same).trans s.arrayType) i) := by
  obtain ⟨i, eq, item⟩ := lookup_iff.mp read
  exact ⟨i, eq, item, same, rfl, rfl, rfl⟩

abbrev Contents (lit : CheckedStaticLiteral) := Fin lit.source.count → Int

variable {lit : CheckedStaticLiteral}

def Valid (lit : CheckedStaticLiteral) (s : Contents lit) :=
  ∀ j, InRange (literalKind lit.source.form) (s j)

theorem initial_valid (lit : CheckedStaticLiteral) : Valid lit (element lit.source) :=
  fun j => values_range _ _ (List.mem_of_getElem? (element_at lit.source j))

/-- All occurrences use the same global. Read the old source before
updating the destination, including when both positions coincide. -/
def Copy.updated (lit : CheckedStaticLiteral) (src dst : Fin lit.source.count)
    (s : Contents lit) (j : Fin lit.source.count) :=
  if j = dst then s src else s j

inductive Write (lit : CheckedStaticLiteral) : (Contents lit → Contents lit) → Type where
  | copy (src dst : Fin lit.source.count) : Write lit (Copy.updated lit src dst)

/-- A return observation is indexed by what it reads in the final state. -/
inductive Observe (lit : CheckedStaticLiteral) : (Contents lit → Int) → Type where
  | cell (pick : Fin lit.source.count) :
      Observe lit (fun s => convertInt .s32 (s pick))

abbrev Returning (lit : CheckedStaticLiteral) := CReturn (Write lit) (Observe lit)

variable {update : Contents lit → Contents lit} {observe : Contents lit → Int}

def Write.assignment {f} (a : Write lit f) : CAssign [] :=
  match f, a with
  | _, .copy src dst =>
    ⟨lit.source.element.type, lit.indexExpr DraftCtx dst, lit.indexExpr DraftCtx src⟩

def Observe.expression {g} (r : Observe lit g) : CExpr DraftCtx CInt32Type :=
  match g, r with
  | _, .cell pick => .cast (lit.indexExpr DraftCtx pick) (by
      cases lit.source with
      | string => exact .charToInt .I32 true
      | table => exact .integer .I32 true)

theorem preserves (p : SequentialProcess (Write lit) update)
    {s : Contents lit} (ok : Valid lit s) : Valid lit (update s) := by
  induction p generalizing s with
  | one a =>
    cases a with
    | copy src dst =>
      intro j
      unfold Copy.updated
      split
      · exact ok src
      · exact ok j
  | seq _ _ first second => exact second (first ok)

variable (body : Returning lit update observe)

theorem result_range (body : Returning lit update observe) (s : Contents lit) :
    InRange .s32 (body.run s).2 := by
  obtain ⟨_,r⟩ := body
  cases r
  exact convert_range _ _

/-- The type of the body determines both the updated table and result.
Admit its complete source cost before requesting a call or a function. -/
structure Admitted (body : Returning lit update observe) (need : SourceRequirement) : Prop where
  writable : lit.source.form ≠ .stringStorage
  accepted : need (body.time Write.assignment Observe.expression)
    (body.cells Write.assignment Observe.expression)

theorem prepareBody (writable : lit.source.form ≠ .stringStorage) {need : SourceRequirement}
    (accepted : need (body.time Write.assignment Observe.expression)
      (body.cells Write.assignment Observe.expression) := by exact sourceCosts) : Admitted body need :=
  ⟨writable,accepted⟩

end LeanC.Native.Static

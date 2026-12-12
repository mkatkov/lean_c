import LeanC.Clight.CompositeDeclarations

namespace LeanC.Clight
open IntegerModel ScalarModel ObjectModel

deriving instance DecidableEq for ScalarKind, PlainMember, NativeMember

def ObjectModel.NativeMember.Valid : NativeMember → Prop
  | .arrayField _ n _ => 0 < n
  | .bitField k w _ p => bitWidthOK k w p = true
  | _ => True

theorem MemberEncoding.valid (d : MemberEncoding α) : d.spec.Valid := by
  cases d with
  | array _ _ h => exact h
  | bits c w p h => exact (bit_width_agrees c w p).trans h
  | _ => trivial

/-- Retain the source proof of a legal bit-field carrier and width. -/
abbrev CheckedMember := { m : NativeMember // m.Valid }

def MemberEncodings.checked : MemberEncodings fs → List CheckedMember
  | .nil => []
  | .cons d ds => ⟨d.spec, d.valid⟩ :: ds.checked

theorem MemberEncodings.checked_specs : (ds : MemberEncodings fs) →
    ds.checked.map Subtype.val = ds.specs
  | .nil => rfl
  | .cons d ds => by rw [checked, List.map_cons, ds.checked_specs]; rfl

end LeanC.Clight

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel

/-- A view of a source declaration by tag, struct/union form and member
specifications. Volatility on a *use* does not change its definition. -/
abbrev Row := Nat × Bool × List CheckedMember

def row : MemberEncodings.Visitor Row := fun u tag ds => (tag, u, ds.checked)

def declarations (u : Bool) (tag : Nat) (ds : MemberEncodings fs) :=
  (ds.collect row ++ [row u tag ds]).eraseDups

/-- Repeated identical declarations are shared. A tag cannot identify
different layouts or be used as both a struct and a union. -/
def UniqueTags (rows : List Row) : Prop := (rows.map Prod.fst).Nodup

instance (rows : List Row) : Decidable (UniqueTags rows) :=
  inferInstanceAs (Decidable (rows.map Prod.fst).Nodup)

def padding : NativeMember → Bool
  | .bitField _ _ _ p => p
  | _ => false

def Earlier (prior : List Row) : NativeMember → Prop
  | .compositeField u tag _ => ∃ fields, (tag, u, fields) ∈ prior
  | _ => True

inductive Ordered : List Row → Prop
  | nil : Ordered []
  | snoc {prior : List Row} (r : Row) (before : Ordered prior)
      (ready : ∀ d ∈ r.2.2, Earlier prior d.val) : Ordered (prior ++ [r])

theorem root_present (u : Bool) (tag : Nat) (ds : MemberEncodings fs) :
    row u tag ds ∈ declarations u tag ds := by
  simp [declarations]

private theorem monotone {xs ys : List Row} (inc : ∀ x ∈ xs, x ∈ ys)
    {m : NativeMember} (h : Earlier xs m) : Earlier ys m := by
  cases m with
  | compositeField =>
    obtain ⟨ms, member⟩ := h
    exact ⟨ms, inc _ member⟩
  | _ => trivial

private theorem append_row {xs : List Row} (r : Row) (ok : Ordered xs.eraseDups)
    (ready : ∀ d ∈ r.2.2, Earlier xs d.val) : Ordered (xs ++ [r]).eraseDups := by
  rw [List.eraseDups_append]
  by_cases h : r ∈ xs
  · simpa [List.removeAll, h] using ok
  · have orig := Ordered.snoc r ok (fun d hd => monotone (fun _ hx => List.mem_eraseDups.mpr hx)
        (ready d hd))
    simpa [List.removeAll, h, List.eraseDups_cons] using orig

private def Follows (xs : List Row) : Prop :=
  ∀ pre : List Row, Ordered pre.eraseDups → Ordered (pre ++ xs).eraseDups

private theorem deps (ds : MemberEncodings fs) :
    Follows (ds.collect row) ∧ ∀ d ∈ ds.checked, Earlier (ds.collect row) d.val := by
  induction ds using MemberEncodings.rec
    (motive_1 := fun _ d => Follows (d.collect row) ∧ Earlier (d.collect row) d.spec) with
  | scalar | bits | array => exact ⟨fun _ h => by simpa [MemberEncoding.collect] using h, trivial⟩
  | composite u tag vol children ih =>
    rw [MemberEncoding.collect]
    refine ⟨?_, ⟨children.checked, List.mem_append_right _ (.head _)⟩⟩
    intro pre ordered
    rw [← List.append_assoc]
    exact append_row _ (ih.1 pre ordered) (fun d hd =>
      monotone (fun _ h => List.mem_append_right _ h) (ih.2 d hd))
  | nil => exact ⟨fun _ h => by simpa [MemberEncodings.collect] using h, by simp [MemberEncodings.checked]⟩
  | cons hd tl first tail =>
    rw [MemberEncodings.collect, MemberEncodings.checked]
    constructor
    · intro pre ordered
      rw [← List.append_assoc]
      exact tail.1 _ (first.1 pre ordered)
    · intro d member
      rcases List.mem_cons.mp member with rfl | later
      · exact monotone (fun _ h => List.mem_append_left _ h) first.2
      · exact monotone (fun _ h => List.mem_append_right _ h) (tail.2 d later)

/-- Topological order is a consequence of the source declaration, even
after sharing repeated subtrees. Clients need no ordering witness. -/
theorem declarations_ordered (u : Bool) (tag : Nat) (ds : MemberEncodings fs) :
    Ordered (declarations u tag ds) := by
  obtain ⟨ordered, ready⟩ := deps ds
  apply append_row _ _ ready
  simpa using ordered [] .nil

end LeanC.Native.Aggregate

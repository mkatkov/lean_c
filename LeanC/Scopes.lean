import LeanC.TypeClasses

/-!
# C Scope System for lean_c

This module defines the scopes.
Scopes define a binding between variables and their types.

In C we have different scopes that define different rules of possible
types.



-/
namespace LeanC
universe u



/- CVarScope defines a scope of variables on block/module level.

CScope contains a list of variable types. Without loss of generality
this structure assumes unique binding between variable name and its
location in the scope. The specific naming and its uniquenebss is
a responsibility of code producer. Here we a re concerned with the
representation of variables.
 -/
-- Member types are already in the index. Store only their class witnesses,
-- so the scope and any aggregate containing it can live in `Type`.
def CMemberWitnesses (P : Type u → Type) : List (Type u) → Type
  | [] => PUnit
  | τ :: τs => P τ × CMemberWitnesses P τs

structure CVarScope (τs : List (Type u)) : Type where
  private ofMembers ::
  members : CMemberWitnesses IsCType τs

@[match_pattern] def CVarScope.nil : CVarScope ([] : List (Type u)) := ⟨PUnit.unit⟩
@[match_pattern] def CVarScope.cons {τs : List (Type u)} (τ : Type u) [h : IsCType τ] (tail : CVarScope τs) :
    CVarScope (τ :: τs) := ⟨h, tail.members⟩

/-- Induct on the original nil/cons construction, recovering every stored witness. -/
@[elab_as_elim, induction_eliminator]
def CVarScope.inductionOnMembers {motive : {ts : List (Type u)} → CVarScope ts → Sort v}
    (nil : motive .nil)
    (cons : ∀ {ts : List (Type u)} (t : Type u) [IsCType t] (rest : CVarScope ts),
      motive rest → motive (.cons t rest)) {ts : List (Type u)} (scope : CVarScope ts) : motive scope :=
  match ts, scope with
  | [], ⟨.unit⟩ => nil
  | t :: ts, ⟨⟨w, tail⟩⟩ => @cons ts t w ⟨tail⟩ (CVarScope.inductionOnMembers nil cons ⟨tail⟩)

/-- Access the actual type-class witness for a parameter by position. -/
@[instance_reducible] def CVarScope.witnessAt {ts : List (Type u)} (params : CVarScope ts) (i : Fin ts.length) :
    IsCType (ts.get i) :=
  match ts, params, i with
  | _ :: _, ⟨⟨w,_⟩⟩, ⟨0,_⟩ => w
  | _ :: _, ⟨⟨_,tail⟩⟩, ⟨j+1,h⟩ => CVarScope.witnessAt ⟨tail⟩ ⟨j,Nat.lt_of_succ_lt_succ h⟩

/-- see more examples in `Types.lean` -/
example := CVarScope.nil


end LeanC

import LeanC.Native.CompositeMembers

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps

def form (u : Bool) : struct_or_union := if u then .Union else .Struct

def lowerRow (r : Row) : composite_definition :=
  .Composite (tempId r.1) (form r.2.1) (lowerMembers 0 r.2.2) noattr

def Built (rows : List Row) (ce : composite_env) : Prop :=
  build_composite_env (rows.map lowerRow) = .OK ce

variable {rows : List Row} {ce : composite_env}

theorem Built.registered (built : Built rows ce) {r : Row} (present : r ∈ rows) :
    ∃ co, PTree.get (tempId r.1) ce = some co ∧
      co.co_members = lowerMembers 0 r.2.2 ∧ co.co_attr = noattr ∧
      co.co_su = form r.2.1 ∧ composite_consistent ce co := by
  obtain ⟨co, h, fields, attrs, su⟩ :=
    build_composite_env_charact (tempId r.1) (form r.2.1) (lowerMembers 0 r.2.2)
      noattr (rows.map lowerRow) ce built (List.mem_map_of_mem (f := lowerRow) present)
  exact ⟨co, h, fields, attrs, su, build_composite_env_consistent _ _ built _ _ h⟩

theorem Built.fresh_iff (built : Built rows ce) (tag : Nat) :
    PTree.get (tempId tag) ce = none ↔ tag ∉ rows.map Prod.fst := by
  constructor
  · intro absent used
    obtain ⟨r, present, rfl⟩ := List.mem_map.mp used
    obtain ⟨co, h, _⟩ := built.registered present
    rw [h] at absent
    contradiction
  · intro fresh
    cases h : PTree.get (tempId tag) ce with
    | none => rfl
    | some co =>
      have old := build_composite_env_domain ce _ _ co built h
      obtain ⟨r, present, eq⟩ := List.mem_map.mp old
      have same : r.1 = tag := tempId_injective (congrArg name_composite_def eq)
      exact False.elim (fresh (List.mem_map.mpr ⟨r,present,same⟩))

private theorem complete_member (built : Built rows ce) (i : Nat) (d : CheckedMember)
    (earlier : Earlier rows d.val) : complete_type ce (type_member (lowerMember i d)) = true := by
  obtain ⟨m, h⟩ := d
  cases m with
  | scalarField m =>
    obtain ⟨k, v⟩ := m
    cases k with
    | scalarInt k => cases k <;> rfl
    | scalarFloat fmt => cases fmt <;> rfl
  | arrayField k n v =>
    cases k with
    | scalarInt k => cases k <;> rfl
    | scalarFloat fmt => cases fmt <;> rfl
  | bitField k w v p =>
    simp only [lowerMember, type_member]
    split <;> rfl
  | compositeField u tag v =>
    obtain ⟨fields, occurs⟩ := earlier
    obtain ⟨co, h, _⟩ := built.registered occurs
    cases u <;> change (PTree.get (tempId tag) ce).isSome = true <;> rw [h] <;> rfl

theorem complete_fields (built : Built rows ce) (start : Nat) (ds : List CheckedMember)
    (ready : ∀ d ∈ ds, Earlier rows d.val) :
    complete_members ce (lowerMembers start ds) = true := by
  induction ds generalizing start with
  | nil => rfl
  | cons hd tl ih =>
    rw [lowerMembers, complete_members]
    exact Bool.and_eq_true_iff.mpr ⟨complete_member built _ hd (ready _ (.head _)),
      ih _ (fun d h => ready _ (.tail _ h))⟩

private theorem add_append (env : composite_env) (xs ys : List composite_definition) :
    add_composite_definitions env (xs ++ ys) =
      match add_composite_definitions env xs with
      | .Error msg => .Error msg
      | .OK env' => add_composite_definitions env' ys := by
  induction xs generalizing env with
  | nil => rfl
  | cons d xs ih =>
    cases d
    rw [List.cons_append, add_composite_definitions, add_composite_definitions]
    split
    · rfl
    · exact ih _

private theorem snoc_success (r : Row) :
    (∃ env, Built (rows ++ [r]) env) ↔
    ∃ prior, Built rows prior ∧ PTree.get (tempId r.1) prior = none ∧
      complete_members prior (lowerMembers 0 r.2.2) = true := by
  unfold Built build_composite_env
  rw [List.map_append]
  erw [add_append]
  cases h : add_composite_definitions (PTree.empty composite) (rows.map lowerRow) with
  | Error => simp
  | OK prior =>
    simp only [List.map_cons, List.map_nil, lowerRow, add_composite_definitions]
    split <;> rename_i out <;> unfold composite_of_def at out <;>
      split at out <;> try split at out
    all_goals simp_all
    exact ⟨_, rfl⟩

theorem unique_snoc (r : Row) : UniqueTags (rows ++ [r]) ↔
    UniqueTags rows ∧ r.1 ∉ rows.map Prod.fst := by
  unfold UniqueTags
  rw [List.map_append, List.nodup_append, List.map_singleton]
  constructor
  · exact fun h => ⟨h.1, fun inRows => h.2.2 _ inRows _ (.head _) rfl⟩
  · rintro ⟨prior, fresh⟩
    refine ⟨prior, by simp, ?_⟩
    rintro a ha b hb rfl
    rw [List.mem_singleton.mp hb] at ha
    exact fresh ha

/-- For source-ordered rows the only possible registration error is a
conflicting tag. CompCert's completeness check follows from this order. -/
theorem registration_iff (ordered : Ordered rows) :
    (∃ env, Built rows env) ↔ UniqueTags rows := by
  induction ordered with
  | nil => exact ⟨fun _ => .nil, fun _ => ⟨PTree.empty composite, rfl⟩⟩
  | snoc r _ ready ih =>
    rw [snoc_success, unique_snoc, ← ih]
    constructor
    · rintro ⟨prior, built, fresh, _⟩
      exact ⟨⟨prior,built⟩, (built.fresh_iff _).mp fresh⟩
    · rintro ⟨⟨prior,built⟩, fresh⟩
      exact ⟨prior, built, (built.fresh_iff _).mpr fresh, complete_fields built _ _ ready⟩

theorem declarations_iff (u : Bool) (tag : Nat) (ds : MemberEncodings fs) :
    (∃ env, Built (declarations u tag ds) env) ↔ UniqueTags (declarations u tag ds) :=
  registration_iff (declarations_ordered u tag ds)

/-- Compute the actual CompCert environment. The caller only checks the
source tags. No target witness or successful decoder is required. -/
def register (u : Bool) (tag : Nat) (ds : MemberEncodings fs)
    (unique : UniqueTags (declarations u tag ds) := by decide) :
    { env : composite_env // Built (declarations u tag ds) env } :=
  match h : build_composite_env ((declarations u tag ds).map lowerRow) with
  | .OK env => ⟨env, h⟩
  | .Error _ => False.elim (by
      obtain ⟨env, built⟩ := (declarations_iff u tag ds).mpr unique
      unfold Built at built
      rw [built] at h
      contradiction)

end LeanC.Native.Aggregate

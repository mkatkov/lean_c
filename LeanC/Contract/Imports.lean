import LeanC.Contract.Scalar
import LeanC.Library

/-! Typed requirements for a library parameterized by its dependencies.
Each dependency uses the program's existing slot and publication proof.
Checking these imports is separate from checking the whole registry. -/
namespace LeanC.Contracts.Scalar
open LeanC.Clight

/-- Each contract is indexed by the parameter and result declarations
of its own import. The implementation is supplied by the program. -/
structure Import where
  params : List ScalarDecl
  result : ScalarDecl
  spec : Spec params result

/-- A library can use any index type for its dependencies. Two indices
can share a slot if that definition meets both specifications. -/
def Imports {K : Type} (p : CProgram.{0}) (req : K → Import) (slot : K → Nat) : Prop :=
  ∀ i, Published p (slot i) (req i).spec

namespace Imports
variable {K L : Type} {p q : CProgram.{0}} {req : K → Import} {slot : K → Nat}

/-- Select a subset, reorder dependencies or reuse a single binding. -/
theorem reindex (h : Imports p req slot) (pick : L → K) :
    Imports p (req ∘ pick) (slot ∘ pick) :=
  fun i => h (pick i)

/-- Only the named definitions need to survive. Every contract clause,
including a clause comparing several runs, follows the definition. -/
theorem transport {next : K → Nat}
    (same : ∀ i, programFindFunc p (slot i) = programFindFunc q (next i)) :
    Imports p req slot ↔ Imports q req next :=
  forall_congr' fun i => Published.transport (same i)

theorem prepend (h : Imports p req slot) (host : CProgram.{0}) :
    Imports (host.appendLibrary p) req (fun i => (programFuncs host).length + slot i) :=
  (transport (fun i => host.library_lookup p (slot i))).mpr h

/-- Adding definitions, including new clients, preserves all previous
imports when the existing bindings are retained. -/
theorem mono (h : Imports p req slot)
    (keep : ∀ {j f}, programFindFunc p j = some f → programFindFunc q j = some f) :
    Imports q req slot := by
  intro i
  obtain ⟨_,_,_,_,_,_,found,meets⟩ := h i
  exact (lookup_iff (keep found)).mpr meets

theorem append (h : Imports p req slot) (lib : CProgram.{0}) :
    Imports (p.appendLibrary lib) req slot :=
  h.mono (CProgram.host_lookup lib)

/-- Sharing a position forces agreement on the actual LeanC declarations,
including distinctions that may disappear in the target signature. -/
theorem alias (h : Imports p req slot) (i j : K) (same : slot i = slot j) :
    (req i).params = (req j).params ∧ (req i).result = (req j).result := by
  obtain ⟨_,_,_,_,_,_,left,_⟩ := h i
  obtain ⟨_,_,_,_,_,_,right,_⟩ := h j
  rw [same] at left
  have eq := CFunc.withParameters.inj (programFindFunc_unique left right)
  exact ⟨eq.1,eq.2.2.2.1⟩

end Imports

/-- Publication requires both coverage and absence of out-of-domain
runs. Two contracts at the same typed slot must therefore have equal
domains, and on each admitted tuple their posts admit a common result. -/
theorem Published.compatible {p : CProgram.{0}} {slot : Nat} {ds : List ScalarDecl}
    {r : ScalarDecl} {a b : Spec ds r} (left : Published p slot a) (right : Published p slot b)
    (xs : ScalarDecl.Arguments ds) :
    (a.requires xs () ↔ b.requires xs ()) ∧
    (a.requires xs () → ∃ z, a.ensures xs () z () ∧ b.ensures xs () z ()) := by
  obtain ⟨_,_,_,_,_,_,found,h⟩ := left
  have k := (lookup_iff found).mp right
  constructor
  · constructor
    · intro allowed
      obtain ⟨run,membership,rfl,_⟩ := h.covers _ _ allowed
      exact k.allowed run membership
    · intro allowed
      obtain ⟨run,membership,rfl,_⟩ := k.covers _ _ allowed
      exact h.allowed run membership
  · intro allowed
    obtain ⟨run,membership,rfl,_⟩ := h.covers _ _ allowed
    exact ⟨run.result,h.ensures run membership,k.ensures run membership⟩

end LeanC.Contracts.Scalar

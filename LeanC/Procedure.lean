import LeanC.ExprCalls
import LeanC.ExprUsage

/-! Static publication for a nonempty finite family of outcomes.
Each outcome already includes all run-time decisions. Merging them
takes place in the resource model, never in the emitted program. -/
namespace LeanC

structure Alternatives (I : Type) where
  first : I
  rest : List I
  complete : ∀ i, i = first ∨ i ∈ rest

namespace Alternatives
variable {I : Type}

def single : Alternatives Unit := ⟨(),[],fun _ => .inl rfl⟩

def search (n : Nat) : Alternatives (Option (Fin n)) :=
  ⟨none,List.ofFn some,by
    rintro (_|i)
    · exact .inl rfl
    · exact .inr (List.mem_ofFn.mpr ⟨i,rfl⟩)⟩

def price (xs : Alternatives I) (charge : I → SourceCosts) : SourceCosts :=
  fun model => xs.rest.foldr (fun i acc => CResource.merge (charge i model) acc)
    (charge xs.first model)

variable {R : Type} [CResourceType R] [CResource R] (law : SourceLaw R) (model : SourceCharges R)

theorem covered (xs : Alternatives I) (charge : I → SourceCosts) (i : I) :
    law.covers (charge i model) (xs.price charge model) := by
  obtain ⟨first,rest,all⟩ := xs
  have member := all i
  unfold price
  dsimp only
  clear all
  induction rest with
  | nil =>
    rcases member with rfl|bad
    · exact law.refl _
    · contradiction
  | cons j rest ih =>
    rw [List.foldr_cons]
    have both := law.merge (charge j model)
      (rest.foldr (fun k acc => CResource.merge (charge k model) acc) (charge first model))
    rcases member with eq|h
    · exact law.trans (ih (.inl eq)) both.2
    · rcases List.mem_cons.mp h with rfl|h
      · exact both.1
      · exact law.trans (ih (.inr h)) both.2

theorem fits (xs : Alternatives I) (charge : I → SourceCosts) (i : I)
    {paths : CExpr.Paths law} {limit : R} (actual : paths.Fits (charge i model))
    (paid : law.covers (xs.price charge model) limit) : paths.Fits limit :=
  actual.weaken (law.trans (covered law model xs charge i) paid)

end Alternatives

/-- Common interface for admitted procedures. Cases are indexed by
input size. Their activation shares a return and parameter convention.
The closed derivations below the function boundary supply the body. -/
structure Procedure where
  formals : List Type
  params : CVarScope formals
  result : Type
  [returnType : IsCFuncReturnType result]
  blockWork : StepCost
  blockCells : CellCost
  calls : List CallSite
  nested : List Nat
  Outcome : Nat → Type
  alternatives : ∀ n, Alternatives (Outcome n)
  charges : {n : Nat} → Outcome n → SourceCosts
  usageAt : {n : Nat} → Outcome n → CExpr.Usage

namespace Procedure
variable (b : Procedure)

def signature := @CFunctionType _ b.params false b.result b.returnType
def work := returnTime b.blockWork
def cells : CellCost := ⟨fun n => b.blockCells.val n + b.formals.length⟩
def activation {n} (i : b.Outcome n) : SourceCosts := SourceCosts.activation (b.charges i) b.formals.length
def price (n : Nat) : SourceCosts := (b.alternatives n).price b.activation
def usage (n : Nat) : CExpr.Usage := fun t m => ∃ i : b.Outcome n, b.usageAt i t m

theorem usage_fits (n : Nat)
    (each : ∀ i : b.Outcome n, (b.usageAt i).Fits (b.work.val n) (b.cells.val n)) :
    (b.usage n).Fits (b.work.val n) (b.cells.val n) := by
  obtain ⟨t,m,run⟩ := (each (b.alternatives n).first).1
  exact ⟨⟨t,m,_,run⟩,fun ⟨i,h⟩ => (each i).2 h⟩

theorem covered {R : Type} [CResourceType R] [CResource R] (law : SourceLaw R)
    (model : SourceCharges R) {n} (i : b.Outcome n) :
    law.covers (b.activation i model) (b.price n model) :=
  Alternatives.covered law model (b.alternatives n) b.activation i

end Procedure
end LeanC

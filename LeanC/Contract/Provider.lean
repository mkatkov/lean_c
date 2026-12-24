import LeanC.Contract.Counted

/-! Select registered search and write providers by their published behavior.
The client can require a different resource envelope and extra clauses.
The resulting call still charges the selected implementation. -/
namespace LeanC.Contracts.Writer
open LeanC.Clight LeanC.Native.Heap WriteThrough

abbrev Requirement (d : ScalarDecl) :=
  ∀ {h : CHeap scalarTarget} {n : Int}, CDynamicMemoryBlock h ⟨d,n⟩ → Fin n.toNat → Rhs.Spec

variable {d : ScalarDecl} {p : CProgram.{u}} {slot : Nat} {r : Rhs d}
    {domain : Int → Prop} {required : Requirement d}

def Meets (r : Rhs d) (domain : Int → Prop) (required : Requirement d) : Prop :=
  ∀ {h : CHeap scalarTarget} {n : Int} (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat),
    Holds (required ref i) Rhs.writes (r.runs ref i domain) ⟨r.time⟩ ⟨r.cells⟩

def Published (p : CProgram.{u}) (slot : Nat) (domain : Int → Prop)
    (required : Requirement d) : Prop :=
  ∃ r : Rhs d, programFindFunc p slot = some (.withWriter r) ∧ Meets r domain required

theorem lookup_iff (found : programFindFunc p slot = some (.withWriter r)) :
    Published p slot domain required ↔ Meets r domain required := by
  constructor
  · rintro ⟨_,atSlot,proof⟩
    cases programFindFunc_unique atSlot found
    exact proof
  · exact fun proof => ⟨_,found,proof⟩

theorem Published.transport {p' : CProgram.{u}} {slot' : Nat}
    (same : programFindFunc p slot = programFindFunc p' slot') :
    Published p slot domain required ↔ Published p' slot' domain required := by
  unfold Published
  rw [same]

theorem Published.refine {next : Requirement d}
    (pub : Published p slot domain required)
    (rel : ∀ {h : CHeap scalarTarget} {n : Int} (ref : CDynamicMemoryBlock h ⟨d,n⟩)
      (i : Fin n.toNat), (required ref i).Refines (next ref i) Rhs.writes) :
    Published p slot domain next := by
  obtain ⟨r,found,proof⟩ := pub
  exact ⟨r,found,fun ref i => (proof ref i).refine (rel ref i)⟩

/-- Exact return, store and history with a caller-specified envelope. -/
def forwarding (d : ScalarDecl) (domain : Int → Prop) (work space : Nat → Nat) :
    Requirement d := fun ref i =>
  { (Rhs.argument (d := d)).spec ref i domain id with time := work, memory := space }

variable {work space : Nat → Nat}

/-- Scalar declarations always have a realizable destination. This keeps
the universal quantification in publication from hiding a missing bound. -/
private theorem oneCell (d : ScalarDecl) :
    ∃ h : CHeap scalarTarget, Nonempty (CDynamicMemoryBlock h ⟨d,1⟩) := by
  refine ⟨((CHeap.empty scalarTarget).allocate .fresh ⟨d,1⟩ (fun _ _ => true)).1,⟨⟨0,?_⟩⟩⟩
  cases d with
  | integer t => cases t with
    | fixed k => cases k <;> rfl
    | character => rfl
  | floating f => cases f <;> rfl

theorem meets_iff : r.Meets domain ↔
    ∀ z, Native.Aggregate.scalarRange d.kind z → domain z → r.output z = z := by
  obtain ⟨_,⟨ref⟩⟩ := oneCell d
  exact ⟨fun ok _ => Rhs.Meets.result ref ⟨0,by decide⟩ ok,r.meetsOf⟩

/-- A replacement must implement the promise on every advertised input
and fit both caps. Its body may have a strictly smaller activation. -/
theorem accepts_iff (found : programFindFunc p slot = some (.withWriter r)) :
    Published p slot domain (forwarding d domain work space) ↔
      r.Meets domain ∧ ∀ n, r.time n ≤ work n ∧ r.cells n ≤ space n := by
  rw [lookup_iff found]
  constructor
  · intro pub
    obtain ⟨h,⟨ref⟩⟩ := oneCell d
    let i : Fin (1 : Int).toNat := ⟨0,by decide⟩
    refine ⟨meets_iff.mpr ?_,(pub ref i).bounds⟩
    intro z fits pre
    exact ((pub ref i).ensures ⟨z,fun _ _ => none,r.output z,
      write (fun _ _ => none) ref i (r.output z),((ref.id,i.val),r.output z)⟩
      ⟨ValidContents.empty h,fits,pre,rfl,rfl,rfl⟩).1
  · rintro ⟨ok,le⟩ h n ref i
    exact { (r.realizes ref i domain).refine (ok ref i) with bounds := le }

/-- Read the implementation from the registry. The proof only eliminates
impossible cases and identifies the scalar declaration. -/
private def bodyAt (entry : Option CFunc.{u})
    (existsBody : ∃ r : Rhs d, entry = some (.withWriter r)) :
    {r : Rhs d // entry = some (.withWriter r)} := by
  cases entry with
  | none => exact False.elim (by obtain ⟨_,eq⟩ := existsBody; cases eq)
  | some f =>
    cases f with
    | @withWriter d' body =>
      have same : d' = d := by obtain ⟨_,eq⟩ := existsBody; cases eq; rfl
      subst d'
      exact ⟨body,rfl⟩
    | _ => exact False.elim (by obtain ⟨_,eq⟩ := existsBody; cases eq)

def select (pub : Published p slot domain (forwarding d domain work space)) : Selection d :=
  let stored := bodyAt (d := d) (programFindFunc p slot) (by
    obtain ⟨body,found,_⟩ := pub
    exact ⟨body,found⟩)
  ⟨stored.val,domain,((accepts_iff stored.property).mp pub).1⟩

theorem select_found (pub : Published p slot domain (forwarding d domain work space)) :
    programFindFunc p slot = some (.withWriter (select pub).body) :=
  (bodyAt (d := d) (programFindFunc p slot) (by
    obtain ⟨body,found,_⟩ := pub
    exact ⟨body,found⟩)).property

end LeanC.Contracts.Writer

namespace LeanC.Contracts.Counted.Published
open BoundedScan Native.Heap LocalBinding

/-- Recover the search's original admission context. Its readiness
covers all lengths. Each use still needs the current slice and arguments. -/
private def searchAt (entry : Option CFunc.{u})
    (present : ∃ ctx, ∃ ready : Traversal.search.Ready ctx,
      entry = some (.withTraversal .search ready)) :
    {ctx : Nat → ScopedDraft Traversal.search.scope //
      ∃ ready : Traversal.search.Ready ctx, entry = some (.withTraversal .search ready)} := by
  cases entry with
  | none => exact False.elim (by obtain ⟨_,_,eq⟩ := present; cases eq)
  | some f =>
    cases f with
    | withTraversal op ready =>
      cases op with
      | search => exact ⟨_,ready,rfl⟩
      | compare => exact False.elim (by obtain ⟨_,_,eq⟩ := present; cases eq)
    | _ => exact False.elim (by obtain ⟨_,_,eq⟩ := present; cases eq)

variable {p : CProgram.{u}} {site : CallSite} {h : CHeap scalarTarget} {w : Contents}
    {n : Nat} {S A : Type} {runs : Traversals n S A}
    {canonical required : Contract Unit (Option (Fin n × A)) S Empty (List Nat)}
    {src : Source h w .search canonical runs}

def pointer (pub : Published p site src required) (use : PointerUse)
    (writers : Nat → WriteThrough.Selection LibcBuffer.byte := fun _ => WriteThrough.direct _) :
    Pointer := by
  let stored := searchAt (programFindFunc p site.slot) (by
    obtain ⟨limits,ready,found,_⟩ := pub.stored
    exact ⟨limits,ready,found⟩)
  have ready : Traversal.search.Ready stored.val := stored.property.elim (fun proof _ => proof)
  have found : programFindFunc p site.slot = some (.withTraversal .search ready) :=
    stored.property.elim (fun _ eq => eq)
  have link : callResolves p site.slot
      (CFunctionType Traversal.search.params false Traversal.VoidPtr)
      Traversal.search.work.val Traversal.search.cells.val := ⟨_,found,rfl,rfl,rfl⟩
  exact ⟨_,link.ref,stored.val,ready,use,writers⟩

theorem pointer_found (pub : Published p site src required) (use : PointerUse)
    (writers : Nat → WriteThrough.Selection LibcBuffer.byte) :
    let b := pub.pointer use writers
    programFindFunc p b.ref.toNat = some (.withTraversal .search b.ready) := by
  let stored := searchAt (programFindFunc p site.slot) (by
    obtain ⟨limits,ready,found,_⟩ := pub.stored
    exact ⟨limits,ready,found⟩)
  obtain ⟨ready,found⟩ := stored.property
  exact found

end LeanC.Contracts.Counted.Published

namespace LeanC.LocalBinding.Pointer.Block
open Contracts Native.Heap LibcScan BoundedScan

variable {b : Pointer} {c : b.Block} {ctx : Nat → ScopedDraft b.scope}
    {prepared : c.Prepared ctx} {p : CProgram.{u}}

/-- Select before registration. Once the caller is stored, the same slots
must still contain the same definitions, even for equivalent providers. -/
theorem links_iff :
    CFunc.Binding.Links (programFindFunc p) (.continued c prepared) ↔
      programFindFunc p b.ref.toNat = some (.withTraversal .search b.ready) ∧
      ∀ slot, slot ≠ b.ref.toNat → b.writerSite slot ∈ c.body.calls →
        programFindFunc p slot = some (.withWriter (b.writers slot).body) := by
  constructor
  · intro links
    constructor
    · simpa only [CFunc.Binding.provider,Pointer.site,ite_true] using links b.site List.mem_cons_self
    · intro slot ne used
      have found := links _ used
      change programFindFunc p slot = some (if slot = b.ref.toNat then
        CFunc.withTraversal .search b.ready else .withWriter (b.writers slot).body) at found
      rw [ite_eq_right ne] at found
      exact found
  · rintro ⟨head,rest⟩ s used
    rcases c.inventory.1 s used with rfl | ⟨ne,_,eq⟩
    · simpa only [CFunc.Binding.provider,Pointer.site,ite_true] using head
    · have actual := rest s.slot ne (eq ▸ used)
      simpa only [CFunc.Binding.provider,ite_eq_right ne] using actual

theorem writerPublished (links : CFunc.Binding.Links (programFindFunc p) (.continued c prepared))
    {slot : Nat} (ne : slot ≠ b.ref.toNat) (used : b.writerSite slot ∈ c.body.calls) :
    let choice := b.writers slot
    Writer.Published p slot choice.domain
      (Writer.forwarding LibcBuffer.byte choice.domain choice.body.time choice.body.cells) :=
  (Writer.accepts_iff ((links_iff.mp links).2 slot ne used)).mpr
    ⟨(b.writers slot).verified,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩

/-- Every search in the same caller can use the existing counted
publication rule on the particular live slice at the point of use. -/
theorem searchPublished (links : CFunc.Binding.Links (programFindFunc p) (.continued c prepared))
    {h : CHeap scalarTarget} {w : Contents} {n start : Nat} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    (ok : ValidContents h w) (slice : LibcDifference.Slice w ref start xs) :
    Counted.Published p b.site (.search ok slice)
      ((traversalSpec Traversal.search.expr (LibcLoop.inv xs) (matchByte xs)).activation
        Traversal.search.params) :=
  ⟨⟨_,b.ready,(links_iff.mp links).1,rfl,rfl,rfl⟩,Contract.Refines.refl _ _⟩

end LeanC.LocalBinding.Pointer.Block

import LeanC.MemoryLibrary
import LeanC.Contract.RecordClientArguments
import LeanC.Contract.ProcedureCall

/-! A caller can recover the admitted body and actual price at the
size of each invocation. The input size of the client need not be the
input size of either writer. -/
namespace LeanC.MemoryLibrary
open LeanC.RecordClient
open LeanC.ConsumeRecord (remaining)

def calls := procedure.calls

theorem inventory : calls = [searchSite,moveSite,fillSite] := rfl

def Imports : Prop :=
  ∀ s ∈ calls, callResolves declarations s.slot s.signature s.declaredTime s.declaredMem

theorem imports : Imports := by
  intro s h
  rw [inventory] at h
  simp only [List.mem_cons,List.not_mem_nil,or_false] at h
  rcases h with rfl|rfl|rfl
  · exact ⟨reader .search,rfl,rfl,rfl,rfl⟩
  · exact ⟨writer .move,rfl,rfl,rfl,rfl⟩
  · exact ⟨writer .fill,rfl,rfl,rfl,rfl⟩

def readIndex : Traversal → Nat
  | .compare => 0
  | .search => 1

def writeIndex : MemoryWriter → Nat
  | .fill => 2
  | .copy => 3
  | .move => 4

theorem readerAt (op : Traversal) :
    programFindFunc declarations (readIndex op) = some (reader op) := by cases op <;> rfl

theorem writerAt (op : MemoryWriter) :
    programFindFunc declarations (writeIndex op) = some (writer op) := by cases op <;> rfl

variable {R : Type} [CResourceType R] [CResource R] (model : SourceCharges R)

theorem readPrice (op : Traversal) (n : Nat) (slots : List Type) :
    (registry.spec.prices model n).invoke slots
      ⟨readIndex op,op.signature,op.work.val,op.cells.val⟩ = op.price n model :=
  registry.spec.lookupPrice model n (readerAt op) .traversal slots

theorem writePrice (op : MemoryWriter) (n : Nat) (slots : List Type) :
    (registry.spec.prices model n).invoke slots
      ⟨writeIndex op,op.signature,op.work.val,op.cells.val⟩ = op.price n model :=
  registry.spec.lookupPrice model n (writerAt op) .procedure slots

theorem accounted {ctx : Nat → Local} (paid : Ready ctx) (n : Nat) :
    (reader .search).AccountedAt (ctx n) 1 n ∧
    ∀ i : Fin n, (writer .move).AccountedAt (ctx n) 4 (remaining i) ∧
      (writer .fill).AccountedAt (ctx n) 2 (i.val+1) :=
  ⟨(paid n).searchPrice,fun i => ⟨(paid n).movePrice i,(paid n).fillPrice i⟩⟩

open LeanC.Native.Heap
open LeanC.LibcBuffer (byte)

theorem publication : Published providers :=
  published (readReady .search) MemoryWriter.move.linearReady MemoryWriter.fill.linearReady

/-- The three imported behaviors give one client contract. Context
obligations use the activation for each cut, including a miss. -/
theorem clientContract {h : CHeap scalarTarget} {dn : Int} {n : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : LibcScan.Bytes n)
    (c : Int) :
    CContext.Satisfies (context n)
      { spec ref start xs with requires := fun d y => d = c ∧ (spec ref start xs).requires d y }
      ConsumeRecord.writes (fun r => r.input = c ∧ runs providers ref start xs r)
      work cells (activation (LibcScan.memchr xs c)) :=
  checkedAt (ready n) publication ref start xs c

/-- The existing providers are stored by identity. This witness is
independent of the caller's choice of additional resources. -/
def dependencies : RecordClient.Imports where
  searchCtx _ := MemoryWriter.linear Traversal.search.scope
  moveCtx _ := MemoryWriter.linear MemoryWriter.move.scope
  fillCtx _ := MemoryWriter.linear MemoryWriter.fill.scope
  search := readReady .search
  move := MemoryWriter.move.linearReady
  fill := MemoryWriter.fill.linearReady

theorem admitted : Publish context := ⟨ready,fun _ => trivial⟩

def invocation : procedure.Invocation .count := .record dependencies admitted
def prepared : procedure.Prepared := .threaded invocation
def consumer : CFunc.{0} := .withProcedure procedure prepared
def library := declarations.addEntry consumer

theorem links : prepared.Links (programFindFunc declarations) := by
  intro dep used
  simp only [prepared,invocation,Procedure.Prepared.imports,Procedure.Prepared.dependencies,
    List.mem_cons,List.not_mem_nil,or_false] at used
  rcases used with rfl|rfl|rfl <;> rfl

theorem combinedCost (n : Nat) :
    programWorstTime library n = work.val n ∧ programWorstMem library n = cells.val n := by
  unfold library programWorstTime programWorstMem
  rw [CProgram.ScalarRegistry.extended]
  simp only [List.foldl_append,List.foldl_cons,List.foldl_nil]
  change max (programWorstTime declarations n) (work.val n) = _ ∧
    max (programWorstMem declarations n) (cells.val n) = _
  have := worst n
  have cap := cost n
  omega

theorem registered : library.LibraryRegistry := by
  apply registry.appendProcedure prepared links
  have t : (⟨programWorstTime library⟩ : StepCost) = work :=
    congrArg StepCost.mk (funext fun n => (combinedCost n).1)
  have m : (⟨programWorstMem library⟩ : CellCost) = cells :=
    congrArg CellCost.mk (funext fun n => (combinedCost n).2)
  change requirement ⟨programWorstTime library⟩ ⟨programWorstMem library⟩
  rw [t,m]
  exact complexity

theorem consumerAt : programFindFunc library 5 = some consumer :=
  CProgram.ScalarRegistry.installed declarations consumer

def consumerSite : CallSite := ⟨5,signature,work.val,cells.val⟩

theorem consumerPrice (n : Nat) (slots : List Type) :
    (registered.spec.prices model n).invoke slots consumerSite = procedure.price n model :=
  registered.spec.lookupPrice model n consumerAt .procedure slots

/-- The very same behavior can now be imported without knowing a cut. -/
theorem consumerContract {h : CHeap scalarTarget} {dn : Int} {n : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : LibcScan.Bytes n) :
    CContext.Satisfies (context n) (spec ref start xs)
      ConsumeRecord.writes (runs providers ref start xs) work cells (procedure.price n) :=
  admitted.satisfies publication ref start xs

open CResource in
theorem coveredAt (law : SourceLaw R) (slots : List Type)
    {h : CHeap scalarTarget} {dn : Int} {n : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (found : Option (Fin n)) :
    (seqCombine (paths law model found) (.single (model.returning formals.length))).Fits
      ((registered.spec.prices model n).invoke slots consumerSite) :=
  ((paths_fit law model ref start found).seq (CExpr.Paths.single_fits _)).weaken
    (prepared.registered model registered.spec consumerAt law slots (n := n) found)

structure SourceVerified : Prop where
  installed : library.LibraryRegistry
  checked : declarations.LibraryRegistry
  readers : ∀ op : Traversal, ∀ n, op.Correct (fun _ => MemoryWriter.linear op.scope) n
  writers : ∀ op : MemoryWriter, ∀ n, op.Correct (fun _ => MemoryWriter.linear op.scope) n
  publishedClient : Published providers
  linked : Imports
  admitted : Ready context
  bound : ∀ n, programWorstTime declarations n ≤ 7+25*n ∧ programWorstMem declarations n ≤ 5
  clientBound : requirement work cells

theorem sourceVerified : SourceVerified :=
  ⟨registered,registry,fun op => op.correct (readReady op),fun op => op.correct op.linearReady,publication,
   imports,ready,worst,complexity⟩

end LeanC.MemoryLibrary

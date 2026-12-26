import LeanC.Contract.ProcedureComplexity
import LeanC.Program

/-! An invocation links by the two definitions it uses. Installing
the result in a linear-time, constant-space library preserves that
requirement on the enlarged registry. -/
namespace LeanC
namespace Procedure.Invocation
variable {a b : Procedure} {route : Procedure.Route} (left : a.Invocation route) (right : b.Invocation .count) (p : Pair route)
    {lib : CProgram.{u}}

/-- Retain both obligations even when the two references have the
same position. Each one requires its own exact provider. -/
theorem compose_links {ctx} (paid : p.Admitted a b ctx) :
    (Prepared.threaded (left.compose right p paid)).Links (programFindFunc lib) ↔
    programFindFunc lib p.first.toNat = some (.withProcedure a left.prepared) ∧
    programFindFunc lib p.second.toNat = some (.withProcedure b (.threaded right)) := by
  simp only [Prepared.Links,Prepared.imports,Prepared.dependencies,List.mem_cons,List.not_mem_nil,
    or_false,forall_eq_or_imp,forall_eq,Pair.site]

theorem thenLinear_links :
    (Prepared.threaded (left.thenLinear right p)).Links (programFindFunc lib) ↔
    programFindFunc lib p.first.toNat = some (.withProcedure a left.prepared) ∧
    programFindFunc lib p.second.toNat = some (.withProcedure b (.threaded right)) :=
  left.compose_links right p (p.accepted (p.composed left.complexity right.complexity))

variable {i j : Nat}
    (first : programFindFunc lib i = some (.withProcedure a left.prepared))
    (second : programFindFunc lib j = some (.withProcedure b (.threaded right)))

/-- Recover the actual typed globals and call references from the two
lookups. The caller need not repeat the library declaration list. -/
def sites (first : programFindFunc lib i = some (.withProcedure a left.prepared))
    (second : programFindFunc lib j = some (.withProcedure b (.threaded right)))
    (before after : Argument ((programFuncs lib).map CFunc.signature) := .forward _) : Pair route :=
  let l : callResolves lib i (Proto route) a.work.val a.cells.val := ⟨_,first,left.signature,rfl,rfl⟩
  let r : callResolves lib j (Proto .count) b.work.val b.cells.val := ⟨_,second,right.signature,rfl,rfl⟩
  ⟨_,l.ref,r.ref,before,after⟩

theorem linksAt
    (before after : Argument ((programFuncs lib).map CFunc.signature) := .forward _) :
    (Prepared.threaded (left.thenLinear right (left.sites right first second before after))).Links
      (programFindFunc lib) :=
  (left.thenLinear_links right _).mpr ⟨first,second⟩

end Procedure.Invocation

/-- Derive the program maximum from the existing registry proof and
the invocation's complexity. The caller supplies only the exact links
and the identity of the library requirement. -/
theorem CProgram.LibraryRegistry.appendLinear {lib : CProgram.{u}} {b : Procedure}
    (ok : lib.LibraryRegistry) (same : lib.requiresCost = RecordClient.requirement)
    (d : b.Invocation .count) (imports : (Procedure.Prepared.threaded d).Links (programFindFunc lib)) :
    (lib.addEntry (.withProcedure b (.threaded d))).LibraryRegistry := by
  apply ok.appendProcedure _ imports
  have previous := ok.spec.cost
  rw [same] at previous ⊢
  apply SourceRequirement.downward (SourceRequirement.sequence previous d.complexity)
  intro n
  unfold programWorstTime programWorstMem
  rw [CProgram.ScalarRegistry.extended]
  simp only [List.foldl_append,List.foldl_cons,List.foldl_nil]
  change max (programWorstTime lib n) (b.work.val n) ≤ programWorstTime lib n + b.work.val n ∧
    max (programWorstMem lib n) (b.cells.val n) ≤ max (programWorstMem lib n) (b.cells.val n)
  omega

/-- Register a new callable composition directly from two slot lookups. -/
theorem CProgram.LibraryRegistry.compose {lib : CProgram.{u}} (ok : lib.LibraryRegistry)
    (same : lib.requiresCost = RecordClient.requirement)
    {a b : Procedure} {route : Procedure.Route} (left : a.Invocation route) (right : b.Invocation .count) {i j : Nat}
    (first : programFindFunc lib i = some (.withProcedure a left.prepared))
    (second : programFindFunc lib j = some (.withProcedure b (.threaded right)))
    (before after : Procedure.Argument ((programFuncs lib).map CFunc.signature) := .forward _) :
    let p := left.sites right first second before after
    (lib.addEntry (.withProcedure (p.body a b) (.threaded (left.thenLinear right p)))).LibraryRegistry :=
  ok.appendLinear same _ (left.linksAt right first second before after)

end LeanC

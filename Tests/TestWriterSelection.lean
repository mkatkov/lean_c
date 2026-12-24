import LeanC.Contract.Provider
import Tests.TestEffectfulComposition

/-! Keep the caller and the import requirement fixed while replacing
the executable provider. All three candidates cost the same. -/
namespace Tests.WriterSelection
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.LocalBinding LeanC.Contracts LeanC.LibcLimits
open Tests.LibcRegister Tests.EffectfulComposition Tests.ArgumentBinding

def constant (z : Int) (ok : InRange .u8 z) : WriteThrough.Rhs byte :=
  .integer (.cast .u8 (.literal .u8 z ok)) (fun _ => z)
    (fun x _ => by
      have base : IntegerTerm.Evaluates (Γ := ScopedDraft (WriteThrough.slots byte))
          (WriteThrough.input .u8 x) (.literal .u8 z ok) z := .literal _ _ ok
      simpa only [convert_preserves ok] using IntegerTerm.Evaluates.cast .u8 base)

abbrev nine := constant 9 (by decide)
abbrev eight := constant 8 (by decide)
def onlyNine (z : Int) := z = 9
def need : Writer.Requirement byte := Writer.forwarding byte onlyNine (fun _ => 7) (fun _ => 2)

def replaceWith (r : WriteThrough.Rhs byte) := declarations.addFunction (.withWriter r)
theorem checked (r : WriteThrough.Rhs byte) : ProgramMeetsSpec (replaceWith r) :=
  CProgram.appendWriteBody LibcRegister.registered r
theorem lookup (r : WriteThrough.Rhs byte) :
    programFindFunc (replaceWith r) 2 = some (.withWriter r) := rfl

theorem samePrice (z : Int) (ok : InRange .u8 z) :
    let other : CFunc.{0} := .withWriter (constant z ok)
    other.signature = writer.signature ∧ other.declaredTime = writer.declaredTime ∧
    other.declaredMem = writer.declaredMem ∧
    (constant z ok).charges loads = (WriteThrough.direct byte).body.charges loads :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem directAccepted : Writer.Published imports 2 onlyNine need :=
  (Writer.accepts_iff (domain := onlyNine) (work := fun _ => 7) (space := fun _ => 2) (lookup .argument)).mpr
    ⟨WriteThrough.Rhs.meetsOf _ (fun _ _ _ => rfl),fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩

theorem accepts : Writer.Published (replaceWith nine) 2 onlyNine need :=
  (Writer.accepts_iff (domain := onlyNine) (work := fun _ => 7) (space := fun _ => 2) (lookup nine)).mpr
    ⟨nine.meetsOf (fun _ _ eq => Eq.symm eq),fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩

theorem rejects : ¬ Writer.Published (replaceWith eight) 2 onlyNine need := by
  intro pub
  have bad := Writer.meets_iff.mp ((Writer.accepts_iff (lookup eight)).mp pub).1 9 (by decide : InRange .u8 9) rfl
  exact (by decide : (8 : Int) ≠ 9) bad

theorem rejectsWider : ¬ nine.Meets (fun _ => True) := by
  intro ok
  have bad := Writer.meets_iff.mp ok 8 (by decide : InRange .u8 8) trivial
  exact (by decide : (9 : Int) ≠ 8) bad

theorem rejectsBudget :
    ¬ Writer.Published (replaceWith nine) 2 onlyNine
      (Writer.forwarding byte onlyNine (fun _ => 6) (fun _ => 2)) := by
  intro pub
  exact (by decide : ¬ 7 ≤ 6) (((Writer.accepts_iff (lookup nine)).mp pub).2 0).1

theorem rejectsExtension :
    ¬ Writer.Published (replaceWith nine) 2 onlyNine
      (fun ref i => (need ref i).extend (fun rs => ∀ a, rs a → a.history.2 ≠ 9)) := by
  intro pub
  have proof := (Writer.lookup_iff (lookup nine)).mp pub original ⟨1,by decide⟩
  obtain ⟨a,run,eq,_⟩ := proof.covers 9 data ⟨valid,(by decide : InRange .u8 9),rfl⟩
  have wrong := (extend_iff.mp proof).2 _ run
  rw [(proof.history a run : a.history = ((original.id,1),a.result)),
    (proof.ensures a run).1,eq] at wrong
  exact wrong rfl

def chosen := Writer.select accepts

open LeanC.LibcScan LeanC.BoundedScan

theorem searchImport : Counted.Published (replaceWith nine) searchSite
    (.search valid frontSlice)
    (CountedSubstitution.capped ((traversalSpec Traversal.search.expr (LibcLoop.inv front)
      (matchByte front)).activation Traversal.search.params)) :=
  Counted.publish (ready := LibcFunction.ready) _ rfl ⟨rfl,rfl,rfl⟩
    (CountedSubstitution.relax _ (fun _ hist => by exact hist.2))

def selected := searchImport.pointer .isNull (fun _ => chosen)
def alternate : selected.Block := usingProvider chosen rfl

theorem selectedBody : chosen.body = nine :=
  by cases programFindFunc_unique (Writer.select_found accepts) (lookup nine); rfl

theorem rejectsOperand : ¬ chosen.domain 8 := by
  change ¬ (8 : Int) = 9
  decide

theorem unchangedCaller : alternate.body = client.body := rfl

theorem quote (n : Nat) (calls : List Type → CallSite → ExactCount) :
    (alternate.body.usingProviders (usingWriter chosen).price n {loads with invoke := calls}).val =
      3*n+7 := by
  rw [unchangedCaller]
  let base := {loads with invoke := calls}
  let charge := fun k (_ : List Type) (site : CallSite) => search.price site.slot k base
  refine Eq.trans (congrArg ExactCount.val
    (client.body.usingProviders_agree _ n base charge ?_)) ?_
  · intro site used k scope
    rw [inventory] at used
    simp only [List.mem_cons,List.not_mem_nil,or_false] at used
    rcases used with rfl | rfl | rfl | rfl <;> rfl
  · rw [← client.body.usingProviders_agree search.price n base charge (fun _ _ _ _ => rfl)]
    exact priced n calls

theorem admitted : alternate.Prepared ctx := by
  refine ⟨?_,?_,?_,?_⟩
  · exact ⟨heap,data,3,original,0,2,bytes,7,valid,by decide,frontSlice,safe⟩
  · rw [unchangedCaller]
    exact ready.paid
  · intro n
    have prior := ready.covered n
    exact ⟨prior.1,prior.2.1,⟨trivial,Nat.le_refl 2⟩,prior.2.2.2⟩
  · exact fun n => ⟨trivial,Nat.le_of_eq (quote n (prices n).invoke)⟩

def caller : CFunc.{0} := .withBinding alternate.body (.continued alternate admitted)
def image := (replaceWith nine).addFunction caller

theorem registered : ProgramMeetsSpec image := by
  refine CProgram.appendBinding (checked nine) (.continued alternate admitted) ?_
  apply Pointer.Block.links_iff.mpr
  refine ⟨searchImport.pointer_found .isNull (fun _ => chosen),?_⟩
  intro slot ne member
  change selected.writerSite slot ∈ client.body.calls at member
  rw [inventory] at member
  simp only [List.mem_cons,List.not_mem_nil,or_false] at member
  rcases member with eq | eq | eq | eq
  · exact False.elim (ne (congrArg CallSite.slot eq))
  · exact False.elim (ne (congrArg CallSite.slot eq))
  · have pos : slot = 2 := congrArg CallSite.slot eq
    subst slot
    exact Writer.select_found accepts
  · exact False.elim (ne (congrArg CallSite.slot eq))

theorem installed (n : Nat) :
    ((registered.prices loads n).invoke search.scope
      ⟨3,caller.signature,caller.declaredTime,caller.declaredMem⟩).val = 3*n+7 := by
  rw [registered.lookupPrice loads n (show programFindFunc image 3 = some caller from rfl) .binding]
  exact quote n loads.invoke

/-- Equal standard costs need not mean equal prices for an extension.
The specialized writer contains one more conversion. -/
def conversions : SourceCharges ExactCount := {loads with conversion := fun _ => ⟨1⟩}

theorem selectedPrice (n : Nat) :
    ((registered.prices conversions n).invoke selected.scope writeSite).val = 3 ∧
    ((EffectfulComposition.registered.prices conversions n).invoke search.scope writeSite).val = 2 := by
  constructor
  · exact congrArg ExactCount.val (registered.lookupPrice conversions n
      (show programFindFunc image 2 = some (.withWriter nine) from rfl) .writer selected.scope)
  · exact congrArg ExactCount.val (EffectfulComposition.registered.lookupPrice conversions n
      (show programFindFunc program 2 = some writer from rfl) .writer search.scope)

theorem oldPriceFails (n : Nat) :
    let old := EffectfulComposition.registered.prices conversions n
    let generous := (ScopedDraft.empty selected.scope).limiting old Examples.CopyIndex.countLaw ⟨1000⟩
    ¬ alternate.checked.Covered generous n := by
  intro old generous covered
  have bad : 3 ≤ 2 := covered.2.1.2
  omega

/-- The contract budget is an upper bound. A cheaper implementation
keeps its actual cost at the source call site. -/
def literal : WriteThrough.Rhs byte :=
  .integer (.literal .u8 9 (by decide)) (fun _ => 9) (fun _ _ => .literal _ _ (by decide))

theorem cheaper : Writer.Published (replaceWith literal) 2 onlyNine need := by
  apply (Writer.accepts_iff (lookup literal)).mpr
  exact ⟨literal.meetsOf (fun _ _ eq => Eq.symm eq),fun _ => ⟨by exact Nat.le_succ 6,Nat.le_refl _⟩⟩

theorem actualCost (n : Nat) :
    ((usingWriter (Writer.select cheaper)).writerSite 2).declaredTime n = 6 := rfl

/-- A contract-equivalent replacement still needs a new binding proof. -/
theorem stale : ¬ ProgramMeetsSpec ((replaceWith nine).addFunction definition) := by
  apply wrongWriter (slot := 3) rfl
  change some (CFunc.withWriter.{0} nine) ≠ some writer
  intro eq
  cases eq

end Tests.WriterSelection

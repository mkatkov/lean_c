import Tests.TestUnifiedTable
import Tests.TestRegisteredContract
import LeanC.Native.Contract.View

/-! Which clauses survive the existing table lowering? Compare a projection
of the source behavior with *all* actual complete Clight runs at the
function boundary. A silent external trace forgets the order of stores. -/
namespace TestContractPreservation
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.Resource LeanC.Contracts TestUnifiedTable
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int} {body : Returning lit update observe}
    {need : SourceRequirement}

export LeanC.Native.ContractView (View project observed exact_view expressible_iff transport)

open TestRegisteredContract
open TestContractExtension (determinedBy)

/-- Recover the two-run extension from the exact registered slot, then
carry it through to all terminating calls in the single-callee image. -/
theorem registered_dependency {p : CProgram.{0}} {slot : Nat} {ctx : DraftCtx}
    {ready : Admitted body ctx.requiresCost} {c : TestContractCore.Contract lit}
    (found : programFindFunc p slot = some (.withSteps body ready))
    (visible : Cell lit → Prop) (pub : Publishes p slot ctx (c.extend (determinedBy visible)))
    (slots : Nat) (xi : ExternalCalls) :
    let actual := observed ready slots xi c.requires
    ∀ x y, actual x → actual y →
      (∀ j, visible j → x.initial j = y.initial j) → x.result = y.result := by
  have full := (lookup_iff (ctx := ctx) found).mp pub
  have unified := ((table_iff _ _ _).mp full).checked.toHolds
  have dep := unified.extensions (liftClause (determinedBy visible)) (.head _)
  dsimp only
  rw [exact_view ready slots xi c.requires full.valid]
  rintro x y ⟨hx,left,_⟩ ⟨hy,right,_⟩ agree
  exact dep ⟨x.initial,x.final,x.result,hx⟩ ⟨y.initial,y.final,y.result,hy⟩ left right agree

namespace Order
open Examples.CopyIndex TestRegisteredContract.Trial

/-- Reverse the two independent writes in the replacement. -/
def reversed : Returning Examples.CopyIndex.lit
    (fun s => Copy.updated _ src middle (Copy.updated _ src dst s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy src dst)) (.one (.copy src middle)),.cell dst⟩

theorem reversedReady : Admitted reversed requiresBody :=
  Copy.admitConstant reversed [] twice_ready.admitted.writable

private theorem same (s : Contents Examples.CopyIndex.lit) :
    alternate.run s = reversed.run s := by
  suffices eq : (alternate.run s).1 = (reversed.run s).1 from
    Prod.ext eq (congrArg (fun t : Contents Examples.CopyIndex.lit => convertInt .s32 (t dst)) eq)
  funext j
  change Copy.updated _ src dst (Copy.updated _ src middle s) j =
    Copy.updated _ src middle (Copy.updated _ src dst s) j
  unfold Copy.updated
  simp only [ite_self]
  split <;> split <;> first | rfl | (exfalso; apply (by decide : dst ≠ middle); subst j; assumption)

theorem identical (slots : Nat) (xi : ExternalCalls) :
    observed alternate_ok.admitted slots xi (Valid _) =
      observed reversedReady slots xi (Valid _) := by
  rw [exact_view _ _ _ _ (fun _ h => h),exact_view _ _ _ _ (fun _ h => h)]
  funext r
  apply propext
  constructor
  · rintro ⟨_,⟨s,valid,eq⟩,silent⟩
    obtain ⟨_,a,b,c,_⟩ := Run.mk.inj eq
    refine ⟨[dst,middle],⟨s,valid,?_⟩,silent⟩
    rw [← same,← a,← b,← c]
    rfl
  · rintro ⟨_,⟨s,valid,eq⟩,silent⟩
    obtain ⟨_,a,b,c,_⟩ := Run.mk.inj eq
    refine ⟨[middle,dst],⟨s,valid,?_⟩,silent⟩
    rw [same,← a,← b,← c]
    rfl

def ordered (behavior : TableRun Examples.CopyIndex.lit → Prop) :=
  ∀ r, behavior r → r.history = [middle,dst]

theorem cannot_recover :
    ¬ ∃ check : View Examples.CopyIndex.lit → Prop,
      ∀ runs, ordered runs ↔ check (project runs) := by
  intro check
  have eq := identical 0 Main.noProviders
  rw [exact_view _ _ _ _ (fun _ h => h),exact_view _ _ _ _ (fun _ h => h)] at eq
  have yes : ordered (runs alternate (Valid _)) := by rintro _ ⟨_,_,rfl⟩; rfl
  have no := ((expressible_iff ordered).mp check _ _ eq).mp yes
  exact (by decide : [dst,middle] ≠ [middle,dst]) (no _ ⟨_,initial_valid _,rfl⟩)

end Order
end TestContractPreservation

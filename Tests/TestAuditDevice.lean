import Examples.SourceObjects
import LeanC.Native.Precision

/-! Does the arithmetic device query imply even the corresponding
Clight frame and transition bounds? Keep the two units separate. -/
namespace Tests.DeviceAudit
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def discard (k : IntKind) : Body k .s32 (fun x : Int => x) (fun _ => 0) :=
  .literal .s32 0

theorem ready (k : IntKind) :
    (discard k).scalar.Prepared (CExpr.constantLimits (parameterTypes [k])).forReturn :=
  prepareScalarConstant _

def f (k : IntKind) := definition (discard k) (ready k)

def lib (k : IntKind) : CProgram.{0} :=
  { mods := [⟨[f k],[]⟩], pool := [], main := 0 }

theorem checked (k : IntKind) : ProgramMeetsSpec (lib k) := by
  apply mkProgramMeetsSpec _ ⟨_,rfl⟩ _ _ _ (by trivial) (by exact programLinksOfNoCalls rfl)
  · intro g h
    change g ∈ [f k] at h
    obtain rfl := List.mem_singleton.mp h
    exact .defined
  · exact fun _ h => by cases h
  · exact fun _ h => by cases h

/-- The return charge observes arity. The expression never reads the
parameter, so the price cannot distinguish these two layouts. -/
theorem same_price {R : Type} [CResourceType R] [CResource R] (prices : SourceCharges R) :
    (f .u8).price .defined 0 prices = (f .u64).price .defined 0 prices := rfl

def target (k : IntKind) := (deliverScalar (discard k).scalar (ready k)).val

theorem different_frames (ge : genv) :
    Resource.frameBytes ge ((target .u8).fn_params ++ (target .u8).fn_vars) = 1 ∧
    Resource.frameBytes ge ((target .u64).fn_params ++ (target .u64).fn_vars) = 8 :=
  ⟨rfl,rfl⟩

def tight : DeviceSpec := { maxCycles := 1, sram := 1, flash := 0, stack := 0 }

theorem certificates (n : Nat) :
    ProgramMeetsSpec (lib .u64) ∧
    programFitsDevice (lib .u64) tight n 0 = true ∧
    programFitsDevice (lib .u64) tight n 1 = false :=
  ⟨checked _,rfl,rfl⟩

theorem one_byte_impossible (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    (ge : genv) (args : List CompCert4Lean.Common.Values.val)
    (m : CompCert4Lean.Common.Memory.mem) (n : Nat) (post : Resource.ReturnPost)
    (t : StepCost) (kept : CellCost) :
    ¬ Resource.Returns Resource.standard (Resource.costs t ⟨fun _ => tight.sram⟩ kept)
      n xi ge (.Internal (target .u64)) args m post := by
  intro h
  have bad := h.frame_le
  change 8 ≤ 1 at bad
  contradiction

theorem one_step_impossible (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    (ge : genv) (args : List CompCert4Lean.Common.Values.val)
    (m : CompCert4Lean.Common.Memory.mem) (n : Nat) (post : Resource.ReturnPost)
    (peak kept : CellCost) (fn : function) :
    ¬ Resource.Returns Resource.standard (Resource.costs ⟨fun _ => tight.maxCycles⟩ peak kept)
      n xi ge (.Internal fn) args m post := by
  intro h
  exact (by decide : ¬ 2 ≤ 1) h.entry_return_le

theorem cannot_price_frame {R : Type} [CResourceType R] [CResource R]
    (prices : SourceCharges R) (read : R → Nat) (ge : genv) :
    let frame := fun k => Resource.frameBytes ge ((target k).fn_params ++ (target k).fn_vars)
    ¬ (read ((f .u8).price .defined 0 prices) = frame .u8 ∧
       read ((f .u64).price .defined 0 prices) = frame .u64) := by
  dsimp only
  rintro ⟨small,wide⟩
  rw [same_price prices, wide, (different_frames ge).1, (different_frames ge).2] at small
  contradiction

open LeanC.Contracts.Scalar

/-- The same ignored parameter in the mixed scalar interface. The domain
contains every possible value of the argument. -/
def ignored (k : IntKind) : ScalarDecl.Body [fixedDecl k] (fixedDecl .s32) id (fun _ => (0 : Int)) :=
  (CheckedInteger.literal .s32 0).inFrame (ds := [fixedDecl k]) id

def promise (k : IntKind) : Spec [fixedDecl k] (fixedDecl .s32) where
  requires _ _ := True
  ensures _ _ x _ := x = (0 : Int)
  modifies _ _ _ := False
  history _ := True
  time _ := 1
  memory _ := 1

theorem verified (k : IntKind) :
    CFunc.VerifiedParameters (ds := [fixedDecl k]) (CExpr.constantLimits [(fixedDecl k).type])
      (promise k) (ignored k) := by
  letI : Nonempty (ScalarDecl.Arguments [fixedDecl k]) := ⟨fun | ⟨0,_⟩ => ⟨convertInt k 0,convert_range k 0⟩⟩
  apply CFunc.VerifiedParameters.ofPrepared (ignored k).prepareReturnConstant
  constructor
  · intro i _ _
    exact ⟨_,⟨i,rfl⟩,rfl,rfl⟩
  · exact fun _ _ => trivial
  · rintro _ ⟨_,rfl⟩
    rfl
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro q member
    cases member

def fits (k : IntKind) (steps bytes : Nat) :=
  CFunc.VerifiedParameters (ds := [fixedDecl k]) (CExpr.constantLimits [(fixedDecl k).type])
    (precise (promise k) steps bytes) (ignored k)

theorem thresholds (k : IntKind) (t m : Nat) :
    fits k t m ↔ 2 ≤ t ∧ bytes k ≤ m := by
  exact (precise_iff (ds := [fixedDecl k]) (b := ignored k) (c := promise k)
    (ctx := CExpr.constantLimits [(fixedDecl k).type]) (steps := t) (bytes := m)).trans
      (and_iff_right (verified k))

theorem distinguished :
    fits .u8 2 1 ∧ ¬ fits .u64 2 1 ∧ ¬ fits .u64 1 8 ∧ fits .u64 2 8 := by
  simp only [thresholds]
  decide

end Tests.DeviceAudit

namespace Tests.PoolAudit
open LeanC LeanC.Native.Static Examples.CopyIndex

/-- Preserve the modules and drop only the independent program pool. -/
def missing : CProgram.{0} := { registry with pool := [] }
def device : DeviceSpec := { maxCycles := 14, sram := 3, stack := 0, flash := 0 }

theorem rejected : ¬ ProgramMeetsSpec missing := by
  intro h
  cases h.layout

theorem omitted (n : Nat) :
    programFitsDevice registry device n 0 = false ∧
    programFitsDevice missing device n 0 = false ∧
    programFitsDevice registry {device with flash := 3} n 0 = true ∧
    programPoolCells missing = 0 ∧ poolCells (missing.mods.flatMap CModule.pool) = 3 ∧
    missing.pool ≠ [cellEntry lit] :=
  ⟨rfl,rfl,rfl,rfl,rfl,by intro eq; cases eq⟩

/-- Splitting a three-cell object has the same total, but changes the
ordered entries required by the checked modules. -/
def splitPool : CProgram.{0} :=
  {registry with pool := [⟨CUInt16Type,1⟩,⟨CUInt16Type,2⟩]}

theorem equal_total (n : Nat) :
    programFitsDevice splitPool {device with flash := 3} n 0 = true ∧
    ¬ ProgramMeetsSpec splitPool := by
  refine ⟨rfl,?_⟩
  intro h
  have impossible : 2 = 1 := congrArg List.length h.layout
  contradiction

theorem units : (cellEntry lit).cells = 3 ∧ (byteEntry lit).cells = 6 := ⟨rfl,rfl⟩
end Tests.PoolAudit

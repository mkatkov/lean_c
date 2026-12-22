import LeanC.CallUsage
import LeanC.StaticConstruction
import Tests.TestLibcPrice

/-!
Can a different provider in the existing registry implement the two
public calls? Test the mandatory source costs before asking for any
pointer semantics, extra resource, or lowering proof.
-/
namespace Tests.LibcBody
open LeanC LeanC.Clight

/-- A limitation of today's executable constructors. This concerns the
declared functions of size, not the costs of individual execution paths. -/
theorem fixed {f : CFunc.{u}} (ok : f.Executable) (n : Nat) :
    f.declaredTime n = f.declaredTime 0 ∧ f.declaredMem n = f.declaredMem 0 := by
  cases ok with
  | @defined _ _ _ _ _ _ b =>
    exact ⟨(b.constant n).1,(b.constant n).2.trans (b.constant 0).2.symm⟩
  | @parameters _ _ _ _ _ _ b _ =>
    exact ⟨congrArg Nat.succ (b.term.scalarCost n).1,
      congrArg (· + _) ((b.term.scalarCost n).2.1.trans (b.term.scalarCost 0).2.1.symm)⟩
  | @caller _ _ _ b k _ _ _ path =>
    exact ⟨(path.costs n).1.trans
        ((congrArg (· + 2*(k+1)) (b.constant n).1).trans (path.costs 0).1.symm),
      (path.costs n).2.trans (((b.constant n).2.trans (b.constant 0).2.symm).trans
        (path.costs 0).2.symm)⟩
  | @computed _ _ _ _ _ _ proof _ =>
    exact ⟨congrArg Nat.succ (proof.fixed n).1,(proof.fixed n).2⟩
  | @steps _ _ _ body _ _ =>
    have costs := Native.Static.Copy.body_costs body
    exact ⟨(costs n).1.trans (costs 0).1.symm,(costs n).2.trans (costs 0).2.symm⟩

/-- Lookup in any checked program forces the caller's declared bounds
to be constant in the size argument, including at zero. -/
theorem resolved_fixed {p : CProgram.{u}} (valid : ProgramMeetsSpec p)
    {slot : Nat} {sig : Type} {t m : Nat → Nat}
    (resolved : callResolves p slot sig t m) (n : Nat) :
    t n = t 0 ∧ m n = m 0 := by
  obtain ⟨f,found,_,rfl,rfl⟩ := resolved
  exact fixed (valid.definition found) n

open Tests.LibcRegister LeanC.BoundedScan

/-- Neither cost contract can be resolved by replacing the declarations,
moving slots, or even changing the requested prototype. -/
theorem no_replacement {p : CProgram.{u}} (valid : ProgramMeetsSpec p)
    (slot : Nat) (sig : Type) (m : Nat → Nat) :
    ¬ callResolves p slot sig LibcRegistry.work m ∧
    ¬ callResolves p slot sig compareWork m := by
  constructor
  · intro r
    have eq := (resolved_fixed valid r 1).1
    change (scanWork LibcMemchr.probeExpr).val 1 + 1 =
      (scanWork LibcMemchr.probeExpr).val 0 + 1 at eq
    rw [LibcLimits.exact_work,LibcLimits.exact_work] at eq
    contradiction
  · intro r
    have eq := (resolved_fixed valid r 1).1
    change (scanWork LibcLimits.difference).val 1 + 1 =
      (scanWork LibcLimits.difference).val 0 + 1 at eq
    rw [(LibcDifference.costs 1).1,(LibcDifference.costs 0).1] at eq
    contradiction

/-- The lookup and resource part of substitution. A replacement at the
same site must still satisfy all older obligations. For a new model, a
body covered by the quoted activation fits the installed call price.
No conclusion about the result of the call follows from this rule. -/
theorem substitute_price {scope : List Type} {ctx : ScopedDraft scope}
    {R : Type} [CResourceType R] [CResource R] {prices : SourceCharges R}
    {law : SourceLaw R} {limit : R} {cost body : SourceCosts}
    {p : CProgram.{u}} {site : CallSite} {g : CFunc.{u}}
    (found : programFindFunc p site.slot = some g)
    (same : funcMatchesCall g site.signature site.declaredTime site.declaredMem)
    (stored : g.sourceCharges = some (α := SourceCosts) body)
    (prior : g.Accounted ctx site.slot)
    (covered : (ctx.limiting prices law limit).coversCall scope site cost)
    (fits : law.covers (body prices) (cost prices)) :
    callResolves p site.slot site.signature site.declaredTime site.declaredMem ∧
    g.Accounted (ctx.limiting prices law limit) site.slot := by
  refine ⟨⟨g,found,same⟩,(g.accounted_iff ctx site.slot prices law limit stored).mpr ⟨prior,?_⟩⟩
  rw [same.1,same.2.1,same.2.2]
  exact law.trans fits covered.2

/-- Storing just the comparison probe would incorrectly require its
work even on empty inputs. The probe alone costs nine, the complete
zero-length call permits four before dispatch and argument evaluation. -/
theorem probe_rejected :
    ¬ (∀ n, exprTimeBound LibcLimits.difference n ≤ compareWork n) := by
  intro enough
  have h := enough 0
  change 9 ≤ 4 at h
  contradiction

open LeanC.Clight.IntegerModel LeanC.SizedCall
open Examples.CopyIndex (countLaw)

/-- Even in the correct parameter scope a measured term can satisfy
all the caller's prices and compute the wrong function. -/
def zero : IntegerTerm (ScopedDraft compareFormals) (.fixed .s32) := .literal .s32 0 (by decide)

def candidate : CFunc.{1} :=
  .measured (params := compareParams) (α := CInt32Type) .mk zero.expr compareWork compareCells
    ⟨fun _ => Nat.zero_le _,fun _ => Nat.zero_le _⟩

/-- A measured expression takes its context universe. ScopedDraft lives in
Type 1. Reuse the two public signatures and the original caller scope. -/
def alternative : CProgram.{1} :=
  { mods := [⟨[candidate],[]⟩,⟨[.leaf (params := Tests.LibcLink.Memchr.params)
      (α := Tests.LibcLink.Memchr.VoidPtr) .mk LibcRegistry.work LibcRegistry.cells],[]⟩],
    main := 0, pool := [] }

/-- The caller retains the existing slots, arguments, count witness,
standard bounds, and the additional load and dispatch limit. The
candidate's own stored charge is covered as well. -/
theorem price_passes (n : Nat) (fits : InRange .u64 n) :
    (programFuncs alternative).map CFunc.signature ++ compareFormals = compareScope ∧
    CountAt compareParams compareArg ⟨2,by decide⟩ LibcPrice.compareLength
      (fun j => if j = 4 then some (.u64,n) else none) n ∧
    CExpr.ResourceProof (compareBudget n) compareCall ∧
    callResolves alternative compareSite.slot compareSite.signature compareWork compareCells ∧
    candidate.Accounted (compareBudget n) compareSite.slot := by
  obtain ⟨count,paid,covered⟩ := (LibcPrice.compare_iff n n (n*2+1) fits).mpr ⟨rfl,Nat.le_refl _⟩
  refine ⟨rfl,count,paid,substitute_price (p := alternative) (g := candidate)
    (body := SourceCosts.activation (zero.expr.operationCharges none) 3)
    rfl ⟨rfl,rfl,rfl⟩ rfl (by trivial) covered ?_⟩
  exact Nat.zero_le _

/-- The stored return term evaluates to zero on every binding. For two
different single bytes this contradicts the verified reference result.
The existing executable check correctly excludes this measured term. -/
theorem wrong_result (env : IntegerBindings) :
    zero.Evaluates env 0 ∧
    ¬ zero.Evaluates env (LibcScan.memcmp (n := 1) (fun _ => 7) (fun _ => 3)) ∧
    ¬ candidate.Executable := by
  refine ⟨.literal ..,?_,fun h => by cases h⟩
  intro h
  have answer : LibcScan.memcmp (n := 1) (fun _ => 7) (fun _ => 3) = 4 := by decide +kernel
  rw [answer] at h
  have : (0 : Int) = 4 := Option.some.inj h.correct
  contradiction

end Tests.LibcBody

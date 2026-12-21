import LeanC.LibraryTables
import LeanC.Native.StaticConstruction

/-! Realize the chosen table positions in the existing Clight data pool.
The call rule starts at the selected internal function. Resolving that
function in a combined code and data image is a separate obligation. -/
namespace LeanC
open Clight Native Native.Static Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int} {body : Returning lit update observe}
    {need : SourceRequirement} {ready : Admitted body need}

/-- The complete store sequence leaves every other block unchanged,
even for a write that repeats the value already present. -/
theorem Native.Static.Copy.written.frame
    {action : SequentialProcess (Write lit) update} {s : Contents lit} {b : block} {m after : mem}
    (run : Copy.written action s b m after) :
    Mem.unchanged_on (fun loc _ => loc ≠ b) m after := by
  induction action generalizing s m after with
  | one op =>
    cases op with
    | copy src dst =>
      exact Mem.store_unchanged_on _ _ _ _ _ _ _ run (fun _ _ ne => ne rfl)
  | seq _ _ l r =>
    obtain ⟨_,first,second⟩ := run
    exact Mem.unchanged_on_trans _ _ _ _ (l first) (r second)

namespace CProgram.Tables
variable {p : CProgram.{u}} {data : List CheckedStaticLiteral} {owner : Nat → Nat}
    (h : p.Tables data owner) {slot : Nat}

/-- All writers see the same initialized memory. Two functions with
the same owner will refer to the same global, even if they have different
code positions. -/
theorem initializedPool (slots : Nat) :
    let prog := poolProgram slots data
    ∃ m, Genv.init_mem (image prog) = some m ∧
      ∀ {slot lit update observe} {body : Returning lit update observe}
        {need} {ready : Admitted body need}
        (found : programFindFunc p slot = some (.withSteps body ready)),
        Initialized (globalenv prog) (poolId slots (owner slot)) lit.source m
          (poolBlock slots (h.lookup found)) := by
  obtain ⟨m,start⟩ := initPool slots data
  refine ⟨m,start,?_⟩
  intro slot lit update observe body need ready found
  obtain ⟨b,live⟩ := global_initialized (installedAt slots (h.lookup found)) start
  rw [block_eq (h.lookup found) live]
  exact live

/-- Derive isolation from the actual successful stores, for arbitrary
current contents. The slot comes from the admitted source definition.
The frame includes every other initialized data position in this environment. -/
theorem runWriter (found : programFindFunc p slot = some (.withSteps body ready))
    (slots : Nat) {m : mem} {s : Contents lit}
    (live : Initialized (globalenv (poolProgram slots data)) (poolId slots (owner slot))
      lit.source m (poolBlock slots (h.lookup found)) s)
    (xi : ExternalCalls) (k : cont) (boundary : call_cont k = k) :
    let ge := globalenv (poolProgram slots data)
    let id := poolId slots (owner slot)
    let b := poolBlock slots (h.lookup found)
    let start := state.Callstate (.Internal (Copy.fn ready id)) [] k m
    Total xi ge start fun xs last =>
      last = .Returnstate (intValue .s32 (body.run s).2) k (memoryOf last) ∧
      events xs = E0 ∧ Copy.written body.action s b m (memoryOf last) ∧
      Initialized ge id lit.source (memoryOf last) b (body.run s).1 ∧
      (∀ {pos other c values}, pos ≠ owner slot →
        Initialized ge (poolId slots pos) other m c values →
        Initialized ge (poolId slots pos) other (memoryOf last) c values) ∧
      Budget start xs last (3 * Copy.writes body.action + 2) 0 0 := by
  let ctx : DraftCtx := { emptyDraft with requiresCost := need }
  have run := Copy.returns (ctx := ctx) ready .nil (standard_tick 0) live xi k boundary
  rw [Copy.body_standard] at run
  apply Total.weaken run
  rintro xs last ⟨⟨_,after,rfl,quiet,stores,rfl⟩,time,space,_⟩
  refine ⟨rfl,quiet,stores,Copy.contents_after body.action ready.writable live stores,?_,
    time,space.space,space.exit⟩
  intro pos other c values distinct prior
  have ne := differentBlocks distinct prior live
  apply prior.preserve
  exact Mem.unchanged_on_implies _ _ _ _ stores.frame (fun loc _ same _ => same.symm ▸ ne)

end CProgram.Tables
end LeanC

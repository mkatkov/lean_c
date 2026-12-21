import LeanC.Contract.TableRead
import Tests.TestContractExtension

/-! A source experiment. Can an unmodified program slot expose a stronger
contract to a caller, including an extension about pairs of executions? -/
namespace TestRegisteredContract
open LeanC LeanC.Clight LeanC.Native.Static TestContractCore TestContractExtension
open LeanC.Clight.IntegerModel

variable {lit : CheckedStaticLiteral} {update : Contents lit → Contents lit}
    {observe : Contents lit → Int} {body : Returning lit update observe}
    {p : CProgram.{0}} {slot : Nat} {ctx : DraftCtx} {c : Contract lit}

/-- Evidence published for a particular program and slot. Registration
retains the original body and its proof, with no second function list. -/
def Publishes (p : CProgram.{0}) (slot : Nat) (ctx : DraftCtx) (c : Contract lit) : Prop :=
  ∃ f : TestContractCore.Function ctx c, programFindFunc p slot = some f.definition

/-- A lookup recovers exactly the guarantees proved for the stored body.
This also rules out proving them with another definition of the same cost. -/
theorem lookup_iff {ready : Admitted body ctx.requiresCost}
    (found : programFindFunc p slot = some (.withSteps body ready)) :
    Publishes p slot ctx c ↔ Satisfies ctx c body := by
  constructor
  · rintro ⟨⟨u,o,b,proof⟩,atSlot⟩
    have eq := programFindFunc_unique atSlot found
    change CFunc.withSteps b proof.admitted = CFunc.withSteps body ready at eq
    cases eq
    exact proof
  · exact fun h => ⟨⟨_,_,body,h⟩,found⟩

export LeanC.Contracts.TableRead (scopeOf reference)

variable {I : Type} [Nonempty I] {values : I → Contents lit} {index : I → Cell lit}
    {ready : Admitted body (constantContext []).requiresCost}

/-- Existing call and subscript rules. The only semantic premise for
selecting the index comes from the contract at the caller's inputs. -/
theorem prepareRead (found : programFindFunc p slot = some (.withSteps body ready))
    (published : Publishes p slot (constantContext []) c)
    (allowed : ∀ i, c.requires (values i))
    (select : ∀ i z t, c.ensures (values i) z t → z = (index i).val) :
    Copy.Prepared body (reference found) values index (constantContext (scopeOf p)) := by
  have h := (lookup_iff (ctx := constantContext []) found).mp published
  exact Copy.prepareConstant body _ values index h.admitted.writable
    (fun i => h.valid _ (allowed i)) (fun i => select i _ _ (h.ensures _ (allowed i)))

/-- Preserve the original writes and callee history. Apply the caller's
postcondition to the load in the table left by the call. -/
theorem read_rule (found : programFindFunc p slot = some (.withSteps body ready))
    (published : Publishes p slot (constantContext []) c)
    (allowed : ∀ i, c.requires (values i))
    (select : ∀ i z t, c.ensures (values i) z t → z = (index i).val)
    (Q : I → Int → Contents lit → Prop)
    (use : ∀ i z t, c.ensures (values i) z t →
      (∀ j, ¬ c.modifies (values i) j → t j = values i j) → Q i (t (index i)) t) :
    Copy.Prepared body (reference found) values index (constantContext (scopeOf p)) ∧
    (∀ i, Q i (Copy.result body values index i) (update (values i)) ∧
      c.history (run body (values i)) ∧
      ∀ j ∈ destinations body.action, c.modifies (values i) j) ∧
    ∀ n, exprTimeFn (Copy.read body ready (reference found)) n ≤ c.time n + 3 ∧
      exprMemFn (Copy.read body ready (reference found)) n ≤ c.memory n := by
  have h := (lookup_iff (ctx := constantContext []) found).mp published
  refine ⟨prepareRead found published allowed select,fun i => ?_,fun n => ?_⟩
  · exact ⟨use i _ _ (h.ensures _ (allowed i)) (h.frame _ (allowed i)),
      h.history _ (allowed i),h.modifies _ (allowed i)⟩
  · have bound := h.bounds n
    obtain ⟨bt,bm,_,_,et,em⟩ := Copy.costs body ready (reference found) n
    rw [bt,bm] at bound
    rw [et,em]
    omega

/-- The dependency of the index transfers to the load if its result is a
fixed function of that index on the admitted inputs. Knowing the index
alone does not constrain unrelated cells of a mutable table. -/
theorem transfer (found : programFindFunc p slot = some (.withSteps body ready))
    (published : Publishes p slot (constantContext []) c)
    (allowed : ∀ i, c.requires (values i))
    (select : ∀ i z t, c.ensures (values i) z t → z = (index i).val)
    (visible : Cell lit → Prop) (clause : determinedBy visible ∈ c.extensions)
    (load : Int → Int) (agrees : ∀ i z t, c.ensures (values i) z t →
      (∀ j, ¬ c.modifies (values i) j → t j = values i j) → t (index i) = load z) :
    Copy.Prepared body (reference found) values index (constantContext (scopeOf p)) ∧
    ∀ i j, (∀ k, visible k → values i k = values j k) →
      Copy.result body values index i = Copy.result body values index j := by
  have h := (lookup_iff (ctx := constantContext []) found).mp published
  refine ⟨prepareRead found published allowed select,?_⟩
  intro i j same
  have eq := h.extensions _ clause _ _ ⟨_,allowed i,rfl⟩ ⟨_,allowed j,rfl⟩ same
  exact (agrees i _ _ (h.ensures _ (allowed i)) (h.frame _ (allowed i))).trans
    ((congrArg load eq).trans (agrees j _ _ (h.ensures _ (allowed j)) (h.frame _ (allowed j))).symm)

namespace Trial
open Examples.CopyIndex TestContractCore.Example
open TestContractExtension

abbrev requiresBody := (constantContext []).requiresCost
abbrev visible (j : Cell Examples.CopyIndex.lit) := j = src
def promised := spec.extend (determinedBy visible)

/-- The original copies the first cell to the middle and then reads
the middle. Its replacement reads the first cell again. -/
def alternate : Returning Examples.CopyIndex.lit
    (fun s => Copy.updated _ src dst (Copy.updated _ src middle s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy src middle)) (.one (.copy src dst)),.cell dst⟩

/-- A third body reads the old last cell, at exactly the same cost. -/
def wrong : Returning Examples.CopyIndex.lit
    (fun s => Copy.updated _ middle dst (Copy.updated _ dst middle s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy dst middle)) (.one (.copy middle dst)),.cell dst⟩

theorem alternate_ok : Satisfies (constantContext []) promised alternate := by
  apply (admission_iff _ spec rfl alternate visible).mpr
  refine ⟨⟨Copy.admitConstant alternate [] twice_ready.admitted.writable,trivial,
    writer.valid.domain,writer.valid.valid,fun _ _ => ⟨rfl,rfl,rfl⟩,
    writer.valid.modifies,writer.valid.history,writer.valid.bounds,?_⟩,rfl⟩
  intro _ h
  cases h

def replacing (f : CFunc.{0}) : CProgram.{0} :=
  {registry with mods := [⟨[f],[cellEntry Examples.CopyIndex.lit]⟩]}

def other := replacing (.withSteps alternate alternate_ok.admitted)
theorem wrongReady : Admitted wrong requiresBody :=
  Copy.admitConstant wrong [] twice_ready.admitted.writable
def bad := replacing (.withSteps wrong wrongReady)

theorem original : Publishes registry 0 (constantContext []) promised :=
  ⟨strengthen writer visible rfl,rfl⟩

theorem replacement : Publishes other 0 (constantContext []) promised :=
  ⟨⟨_,_,alternate,alternate_ok⟩,rfl⟩

theorem different : programFindFunc registry 0 ≠ programFindFunc other 0 := by
  change some definition ≠ some (CFunc.withSteps alternate alternate_ok.admitted)
  intro eq
  have parts := CFunc.withSteps.inj (Option.some.inj eq)
  have same : twice = alternate := eq_of_heq parts.2.2.2.1
  let lastRead := fun {u o} (b : Returning Examples.CopyIndex.lit u o) =>
    b.action.fold (R := Cell Examples.CopyIndex.lit)
      (fun {f} w => match f, w with | _, .copy j _ => j) (fun _ j => j)
  exact (by decide : middle ≠ src) (congrArg lastRead same)

theorem wrong_rejected : ¬ Publishes bad 0 (constantContext []) promised := by
  intro h
  have ok := (lookup_iff (body := wrong) (ready := wrongReady) (ctx := constantContext [])
    (p := bad) (slot := 0) rfl).mp h
  exact (by decide : dst ≠ src) ((admission_iff _ spec rfl wrong visible).mp ok).2

/-- The slot, prototype, costs, call tree and array syntax coincide.
An expression contract must retain its registry evidence. -/
theorem same_syntax :
    Copy.read twice twice_ready.admitted callee = Copy.read alternate alternate_ok.admitted callee ∧
    Copy.read twice twice_ready.admitted callee = Copy.read wrong wrongReady callee ∧
    Copy.Prepared twice callee data id (constantContext slots) ∧
    Copy.Prepared wrong callee data (fun _ => middle) (constantContext slots) ∧
    Copy.result twice data id 2 = 2 ∧ Copy.result wrong data (fun _ => middle) 2 = 1 :=
  ⟨rfl,rfl,twice_ready,Copy.prepareConstant _ _ _ _ wrongReady.writable
    Examples.CopyIndex.ready.valid (by decide),rfl,rfl⟩

private theorem checked (f : CFunc.{0}) (defined : f.Executable) (none : f.calls = [])
    (nested : f.nested = []) (cost : (replacing f).requiresCost
      ⟨programWorstTime (replacing f)⟩ ⟨programWorstMem (replacing f)⟩) :
    ProgramMeetsSpec (replacing f) := by
  have quiet : programCallsComputed (replacing f) = [] := congrArg (· ++ []) none
  have flat : programNestedComputed (replacing f) = [] := congrArg (· ++ []) nested
  refine mkProgramMeetsSpec _ ⟨f,rfl⟩ ?_ ?_ ?_ cost (programLinksOfNoCalls quiet)
  · intro g hg
    obtain rfl := List.mem_singleton.mp (show g ∈ [f] from hg)
    exact defined
  · intro _ h; rw [quiet] at h; cases h
  · intro _ h; rw [flat] at h; cases h

theorem both_checked : ProgramMeetsSpec other ∧ ProgramMeetsSpec bad :=
  ⟨checked _ .steps rfl rfl ⟨trivial,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩,
   checked _ .steps rfl rfl ⟨trivial,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩⟩

/-- All valid tables whose first cell is a usable index, including arbitrary
initial values in the two overwritten cells. -/
structure Input where
  state : Contents Examples.CopyIndex.lit
  index : Fin 3
  valid : Valid Examples.CopyIndex.lit state
  first : state src = index.val

instance : Nonempty Input := ⟨data 2,2,Examples.CopyIndex.ready.valid 2,rfl⟩

private theorem selected (i : Input) (z : Int) (t : Contents Examples.CopyIndex.lit)
    (post : promised.ensures i.state z t) : z = i.index.val := by
  rw [post.1,i.first]
  exact (by decide : ∀ j : Fin 3, convertInt .s32 j.val = j.val) i.index

private theorem loaded (i : Input) (z : Int) (t : Contents Examples.CopyIndex.lit)
    (post : promised.ensures i.state z t)
    (frame : ∀ j, ¬ promised.modifies i.state j → t j = i.state j) :
    ∀ j, t j = i.state src := by
  intro j
  have all : j = src ∨ j = middle ∨ j = dst := (by decide : ∀ k : Cell Examples.CopyIndex.lit,
    k = src ∨ k = middle ∨ k = dst) j
  rcases all with rfl | rfl | rfl
  · exact frame _ (by change ¬ (src = middle ∨ src = dst); decide)
  · exact post.2.1
  · exact post.2.2

variable {u : Contents Examples.CopyIndex.lit → Contents Examples.CopyIndex.lit}
    {o : Contents Examples.CopyIndex.lit → Int}
    {b : Returning Examples.CopyIndex.lit u o} {ok : Admitted b requiresBody}

/-- One proof for every implementation of the published contract.
The exact lookup supplies the typed reference in the program scope. -/
theorem client (found : programFindFunc p slot = some (.withSteps b ok))
    (pub : Publishes p slot (constantContext []) promised) :
    Copy.Prepared b (reference found) Input.state Input.index (constantContext (scopeOf p)) ∧
    (∀ i : Input, Copy.result b Input.state Input.index i = i.state src ∧
      (∀ j, u i.state j = i.state src) ∧ destinations b.action = [middle,dst]) ∧
    (∀ n, exprTimeFn (Copy.read b ok (reference found)) n ≤ 17 ∧
      exprMemFn (Copy.read b ok (reference found)) n ≤ 3) := by
  obtain ⟨admitted,post,bounds⟩ := read_rule (values := Input.state) (index := Input.index)
    found pub Input.valid selected (fun i z t => z = i.state src ∧ ∀ j, t j = i.state src)
    (fun i z t h frame => ⟨loaded i z t h frame _,loaded i z t h frame⟩)
  exact ⟨admitted,fun i => ⟨(post i).1.1,(post i).1.2,(post i).2.1⟩,bounds⟩

/-- Use the registered two-run extension on the complete caller domain. -/
theorem dependent_read (found : programFindFunc p slot = some (.withSteps b ok))
    (pub : Publishes p slot (constantContext []) promised) :
    ∀ i j : Input, i.state src = j.state src →
      Copy.result b Input.state Input.index i = Copy.result b Input.state Input.index j := by
  have pair := transfer (values := Input.state) (index := Input.index)
    found pub Input.valid selected visible (.head _) id (by
      intro i z t post frame
      exact (loaded i z t post frame _).trans (i.first.trans (selected i z t post).symm))
  intro i j same
  exact pair.2 i j (fun _ eq => eq.symm ▸ same)

end Trial
end TestRegisteredContract

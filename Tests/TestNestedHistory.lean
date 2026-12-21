import LeanC.Native.Contracts
import LeanC.OperationSequence
import Tests.TestWriteHistory

/-! Two invocations of the same definition, each storing the old value
twice. Both calls operate on the same initialized block. -/
namespace TestNestedHistory
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static LeanC.Native.Resource
open LeanC.Contracts.Table LeanC.Contracts.TableRead LeanC.Native.WriteHistory
open Examples.CopyIndex TestWriteHistory.Examples
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev initial := element lit.source
def spec : TableContract lit where
  requires _ s := s = initial
  ensures _ s z t := z = 1 ∧ t = s
  modifies _ _ j := j = dst
  history r := r.history = [dst,dst]
  time _ := 14
  memory _ := 3

theorem unchanged : (repeated.run initial).1 = initial := by
  funext j
  change Copy.updated _ dst dst (Copy.updated _ dst dst initial) j = initial j
  unfold Copy.updated
  split <;> simp_all

theorem writer : CFunc.VerifiedSteps (constantContext []) spec repeated := by
  refine ⟨admitted,⟨_,rfl⟩,?_,⟨⟨?_,?_,?_,?_,?_,?_,?_⟩,admitted.accepted,trivial⟩⟩
  · rintro _ rfl; exact initial_valid _
  · exact fun _ s ok => ⟨_,⟨s,ok,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨_,ok,rfl⟩; exact ok
  · rintro _ ⟨_,rfl,rfl⟩; exact ⟨rfl,unchanged⟩
  · rintro _ ⟨_,_,rfl⟩ j mem
    exact (List.mem_cons.mp mem).elim id List.mem_singleton.mp
  · rintro _ ⟨_,_,rfl⟩; rfl
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro _ h; cases h

def imageOfWriter : CProgram.{0} :=
  {registry with mods := [⟨[writer.definition],[cellEntry lit]⟩]}

abbrev inputs (_ : Unit) := initial
abbrev index (_ : Unit) := middle
abbrev ctx := budget 34 3
abbrev size (_ : Unit) := 0

theorem verified :
    CExpr.VerifiedTableRead (p := imageOfWriter) (slot := 0) (b := repeated)
      (limits := constantContext []) (ready := admitted) ctx spec rfl inputs index := by
  have h : Copy.Prepared repeated callee inputs index ctx :=
    (Copy.fits_iff _ _ _ _ 34 3).mpr ⟨admitted.writable,inferInstance,fun _ => initial_valid _,
      fun _ => rfl,by decide,by decide⟩
  refine (propagation_iff (ctx := ctx) (p := imageOfWriter) (slot := 0) (b := repeated)
    (ready := admitted) (c := spec) (values := inputs) (index := index) rfl
    ⟨_,_,_,writer,rfl⟩ (fun _ => rfl) (fun _ _ _ post => post.1) h.admitted).mpr
      ⟨h.invocation,h.accounted,h.resources,?_⟩
  intro _ mem; cases mem

abbrev source := Copy.read repeated verified.prepared.admitted callee

/-- Admission of the pair includes a single joint work and storage check. -/
theorem pair : CExpr.SequenceProof ctx source none source none :=
  verified.prepared.resources.seq verified.prepared.resources

theorem limits (n : Nat) : pair.time.val n = 34 ∧ pair.cells.val n = 3 := by
  have e := Copy.costs repeated verified.prepared.admitted callee n
  have cost := source.standard n
  change (source.resource CExpr.work).val n + (source.resource CExpr.work).val n = 34 ∧
    max ((source.resource CExpr.scratch).val n) ((source.resource CExpr.scratch).val n) = 3
  rw [cost.1,cost.2]
  exact ⟨congr (congrArg Nat.add e.2.2.2.2.1) e.2.2.2.2.1,
    (Nat.max_self _).trans e.2.2.2.2.2⟩

def code := (verified.prepared.covered size .nil).deliver.val
abbrev ge := globalenv (Copy.linked slots.length admitted)
abbrev init (m) := Initialized ge (poolId slots.length 0) lit.source m (tempId 0) initial

theorem once (xi : ExternalCalls) (fn : function) (k : cont) (le : temp_env) {m}
    (live : init m) :
    let start := state.State fn code k empty_env le m
    Total xi ge start fun xs last =>
      Actual xi ge start xs last ∧
      (∃ out after, last = .State fn .Sskip k empty_env out after ∧ init after) ∧
      (∀ js, Nested xi ge lit (tempId 0) xs last js ↔ js = [dst,dst]) := by
  intro start
  apply Total.weaken ((verified.implements size .nil standard_tick () xi).2 _ live fn k le)
  rintro xs last ⟨path,⟨_,after,out,⟨i,rfl⟩,_,done,_,final,log⟩,_⟩
  refine ⟨path,⟨_,_,done,?_⟩,log⟩
  unfold init
  rw [← unchanged]
  exact final

/-- Both reads start from the actual initialized table. Observe the first
invocation even with the entire second read present in its suffix. -/
theorem successive :
    (∀ n, pair.time.val n = 34 ∧ pair.cells.val n = 3) ∧
    ∃ m, CompCert4Lean.Common.Globalenvs.Genv.init_mem (image (Copy.linked slots.length admitted)) =
        some m ∧ init m ∧
      ∀ xi : ExternalCalls, ∀ fn k le,
        let start := state.State fn (.Ssequence code code) k empty_env le m
        Total xi ge start fun history last =>
          Actual xi ge start history last ∧
          ∃ xs ys out mid,
            let first := state.State fn code (.Kseq code k) empty_env le m
            let again := state.State fn code k empty_env out mid
            history = (E0,first) :: (xs ++ (E0,again) :: ys) ∧
            Actual xi ge again ys last ∧
            (∀ js, Nested xi ge lit (tempId 0) (xs ++ (E0,again) :: ys) last js ↔
              js = [dst,dst]) ∧
            (∀ js, Nested xi ge lit (tempId 0) ys last js ↔ js = [dst,dst]) := by
  obtain ⟨⟨m,created,live⟩,_⟩ := Copy.initialized slots.length admitted
  refine ⟨limits,m,created,live,?_⟩
  intro xi fn k le start
  apply Total.record
  have beginStep := Main.begin_sequence xi ge fn code code k empty_env le m
  refine .step ⟨_,_,(beginStep _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr next edge
  obtain ⟨rfl,rfl⟩ := (beginStep _ _).mp edge
  apply Total.thenDo (once xi fn (.Kseq code k) le live)
  rintro xs _ ⟨_,⟨out,mid,rfl,initMid⟩,first⟩
  have resume := Main.resume_sequence xi ge fn code k empty_env out mid
  refine .step ⟨_,_,(resume _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr next edge
  obtain ⟨rfl,rfl⟩ := (resume _ _).mp edge
  apply Total.weaken (once xi fn k out initMid)
  rintro ys last ⟨path,_,second⟩
  refine ⟨xs,ys,out,mid,rfl,path,fun js => ?_,second⟩
  exact Nested.append_iff ((first _).mpr rfl) ⟨edge,path⟩

end TestNestedHistory

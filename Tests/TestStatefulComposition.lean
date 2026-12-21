import LeanC.Native.Contract.TableArguments
import Examples.SourceCall
import Tests.TestRegisteredContract
import Tests.TestUnifiedTable

namespace TestStatefulComposition.Trial
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.IntegerCall LeanC.Contracts.Table Examples.CopyIndex
open LeanC.Contracts.TableArguments LeanC.Native.TableArguments
open Examples.CopyIndex.Mixed (Input finish target pick)
open Examples.IntegerSum (Kinds sum)
open TestRegisteredContract.Trial (alternate alternate_ok promised visible)

/-- The second writer assumes that the first two cells agree on entry. -/
def second : TableContract lit where
  requires _ s := Valid lit s ∧ s middle = s src
  ensures _ s z t := z = convertInt .s32 (s middle) ∧ t dst = s middle
  modifies _ _ a := a = dst
  history r := r.history = [dst]
  time _ := 9
  memory _ := 3

theorem finish_ok : CFunc.VerifiedSteps (constantContext []) second finish := by
  have admit := Copy.admitConstant finish [] ready.admitted.writable
  refine ⟨admit,⟨fun _ => 0,fun _ => by show InRange .u16 0; decide,rfl⟩,fun _ h => h.1,
    ⟨⟨?_,?_,?_,?_,?_,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by intro _ h; cases h⟩,
      admit.accepted,trivial⟩⟩
  · exact fun _ s ok => ⟨_,⟨s,ok,rfl⟩,rfl,rfl⟩
  · rintro _ ⟨_,ok,rfl⟩; exact ok
  · rintro _ ⟨_,_,rfl⟩; exact ⟨rfl,rfl⟩
  · rintro _ ⟨_,_,rfl⟩ j mem; exact List.mem_singleton.mp mem
  · rintro _ ⟨_,_,rfl⟩; rfl

def specs : Fin 2 → TableContract lit
  | ⟨0,_⟩ => TestUnifiedTable.lift promised
  | ⟨1,_⟩ => second

def args (s : Input) : ParamValues Kinds := fun j =>
  ⟨convertInt (Kinds.get j) (convertInt .s32 (s.val src)),convert_range _ _⟩

def inv (s : Input) (n : Nat) (t : Contents lit) :=
  t src = s.val src ∧ (0 < n → t middle = s.val src) ∧ (1 < n → t dst = s.val src)

variable {ps : Fin 2 → Copy.Producer Mixed.slots lit}
    (checked : ∀ j, CFunc.VerifiedSteps (constantContext []) (specs j) (ps j).body)
include checked

theorem ordered (s : Input) :
    Copy.actualValues ps Kinds pick s.val = args s ∧
      inv s 2 (Copy.afterCalls ps Kinds pick s.val) := by
  refine chain checked (inv s) (args s) ?_ ?_ ⟨rfl,by simp,by simp⟩ s.property
  · intro j t h valid
    match j with
    | ⟨0,_⟩ => exact valid
    | ⟨1,_⟩ => exact ⟨valid,(h.2.1 Nat.zero_lt_one).trans h.1.symm⟩
  · intro j u x t h post frame
    match j with
    | ⟨0,_⟩ =>
      have eq : x = convertInt .s32 (u src) := post.1
      rw [eq,h.1]
      exact ⟨⟨(frame src (by show ¬ (src = middle ∨ src = dst); decide)).trans h.1,fun _ => post.2.1.trans h.1,
        fun bad => False.elim (Nat.lt_irrefl 1 bad)⟩,rfl⟩
    | ⟨1,_⟩ =>
      have eq : x = convertInt .s32 (u middle) := post.1
      have mid := h.2.1 Nat.zero_lt_one
      rw [eq,mid]
      exact ⟨⟨(frame src (by decide : src ≠ dst)).trans h.1,fun _ => (frame middle (by decide : middle ≠ dst)).trans mid,
        fun _ => post.2.trans mid⟩,rfl⟩

def consumer := (Examples.IntegerSum.body.atInputs args).scalar

/-- The consumer has already been proved on a tuple specified independently
of either producer. Its very same expression fits for every replacement. -/
theorem caller
    (unique : ∀ j k, (ps j).slot.toNat = (ps k).slot.toNat → j = k)
    (distinct : ∀ j, (ps j).slot.toNat ≠ target.toNat) :
    ∃ body : ScalarBodyFor Kinds (fixedDecl .s32)
        (fun s : Input => Copy.actualValues ps Kinds pick s.val) (fun s => sum (args s)),
      body.term.expr = consumer.term.expr ∧
      Copy.Applied Subtype.val ps pick body target (Mixed.budget 34 3) := by
  apply substitute checked consumer (fun i => (ordered checked i).1)
    unique distinct ready.admitted.writable Subtype.property
  · decide +kernel
  · decide +kernel
  · decide

omit checked

def producers (replace : Bool) : Fin 2 → Copy.Producer Mixed.slots lit
  | ⟨0,_⟩ => if replace then ⟨⟨2,rfl⟩,alternate⟩ else ⟨⟨2,rfl⟩,twice⟩
  | ⟨1,_⟩ => ⟨⟨0,rfl⟩,finish⟩

theorem verified (replace : Bool) (j : Fin 2) :
    CFunc.VerifiedSteps (constantContext []) (specs j) ((producers replace j).body) := by
  match j with
  | ⟨0,_⟩ =>
    cases replace
    · exact (TestUnifiedTable.table_iff _ promised twice).mp
        (TestContractExtension.strengthen TestContractCore.Example.writer visible rfl).valid
    · exact (TestUnifiedTable.table_iff _ promised alternate).mp alternate_ok
  | ⟨1,_⟩ => exact finish_ok

open LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Both linked calls start from the actual initializer [2,0,1]. Applying
the second contract there would be invalid. At dispatch both converted
arguments are 2 and the table is [2,2,2]. -/
theorem linked (replace : Bool) :
    let s : Input := ⟨element lit.source,initial_valid lit⟩
    ¬ second.requires () s.val ∧ sum (args s) = 4 ∧
    ∃ (body : ScalarBodyFor Kinds (fixedDecl .s32)
        (fun i : Input => Copy.actualValues (producers replace) Kinds pick i.val)
        (fun i => sum (args i)))
      (h : Copy.Applied Subtype.val (producers replace) pick body target (Mixed.budget 34 3)),
      body.term.expr = consumer.term.expr ∧
      let size := fun _ : Input => lit.source.count
      let ge := globalenv h.linked
      let operands := h.operands (ctx := Mixed.budget 34 3) size .nil (tempId 0) standard_tick
      ∃ m, CompCert4Lean.Common.Globalenvs.Genv.init_mem (image h.linked) = some m ∧
        ∀ xi le,
        operands.Ready s xi ge empty_env le m ∧
        (∀ tr last after vals, operands.Eval s le m tr last after vals →
          tr = E0 ∧ vals = actuals (bindingsFor (args s) 0) ∧
          (∃ t, Initialized ge (poolId (Mixed.slots.length + Kinds.length) 0)
            lit.source after (tempId 0) t ∧ inv s 2 t) ∧
          ∀ j, j ≤ Mixed.slots.length → PTree.get (tempId j) last = PTree.get (tempId j) le) ∧
        ∀ f c, h.Execution (ctx := Mixed.budget 34 3) size .nil (tempId 0) standard_tick s
          (h.covered size .nil).deliver.val ge empty_env m xi f c le := by
  intro s
  obtain ⟨body,same,h⟩ := caller (verified replace) (by cases replace <;> decide)
    (by cases replace <;> decide)
  refine ⟨fun bad => (by decide : (0 : Int) ≠ 2) bad.2,rfl,body,h,same,?_⟩
  intro size ge operands
  obtain ⟨⟨m,initialized,init⟩,links⟩ := h.initialized
  refine ⟨m,initialized,fun xi le => ?_⟩
  have pair := dispatch h size .nil (tempId 0) standard_tick (i := s) (xi := xi)
    (le := le) links init (args s) (inv s 2) (ordered (verified replace) s)
  exact ⟨pair.1,pair.2,fun f c => h.implements (ctx := Mixed.budget 34 3) size .nil _ standard_tick xi f c le links init⟩

end TestStatefulComposition.Trial

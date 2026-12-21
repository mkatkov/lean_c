import Tests.TestOperandComposition
import LeanC.Native.CallIndex
import Examples.SourceObjects

/-! The entry obligations shared by binary operations and two-argument
calls. Source resource admission, linking and code identity are separate. -/
namespace TestOperandSubstitution
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {I : Type u} {size : I → Nat} {k j : IntKind} {S : Type v}

/-- Each operand relates its own outcome to a source transition with the
converted value. The source join and the consumer proofs are independent of
the operand implementations. A replacement still needs its correspondence
proof and must preserve the saved temporary on the reached states. -/
theorem substitute
    (a : BinaryInteger.Operand ctx extras size k) (b : BinaryInteger.Operand ctx extras size j)
    (i : I) (xi g e le m)
    (s : S) (Q : S → Prop) (L R : S → Int → S → Prop)
    (rep : S → temp_env → mem → Prop) (observed : S → trace → S → Prop)
    (init : rep s le m)
    (first : ∀ l mem₀, rep s l mem₀ → a.pre i xi g e l mem₀ ∧
      ∀ t mid changed x, a.post i l mem₀ t mid changed x →
        ∃ u, L s x u ∧ rep u mid changed ∧ observed s t u)
    (second : ∀ u, Q u → ∀ mid changed, rep u mid changed → b.pre i xi g e mid changed ∧
      ∀ t last after y, b.post i mid changed t last after y →
        ∃ v, R u y v ∧ rep v last after ∧ observed u t v)
    (join : ∀ x u, L s x u → Q u)
    (frame : ∀ u, Q u → ∀ mid changed, rep u mid changed →
      ∀ r last after y, b.post i mid changed r last after y →
        PTree.get a.slot last = PTree.get a.slot mid) :
    let args := BinaryInteger.operands a b
    args.Ready i xi g e le m ∧
    (∀ {d} (op : BinaryInteger k j d),
      (∀ x u y v, L s x u → R u y v → ∃ z, op.Apply x y z) →
      op.Defined a b i le m) ∧
    (∀ tr last after vs, args.Eval i le m tr last after vs →
      ∃ x u y v t r, L s x u ∧ R u y v ∧ rep v last after ∧
        observed s t u ∧ observed u r v ∧ tr = Eapp t r ∧ vs = [intValue k x,intValue j y]) ∧
    (∀ pre : Arguments.Requires I,
      (∀ x u y v, L s x u → R u y v → ∀ last after, rep v last after →
        pre i xi g [intValue k x,intValue j y] after) →
      ∀ tr last after vs, args.Eval i le m tr last after vs → pre i xi g vs after) := by
  intro args
  obtain ⟨start,left⟩ := first le m init
  have both {t mid changed x r last after y}
      (h : a.post i le m t mid changed x) (k : b.post i mid changed r last after y) :
      ∃ u v, L s x u ∧ R u y v ∧ rep v last after ∧ observed s t u ∧ observed u r v := by
    obtain ⟨u,step,here,seen⟩ := left _ _ _ _ h
    obtain ⟨v,next,there,more⟩ := (second u (join x u step) mid changed here).2 _ _ _ _ k
    exact ⟨u,v,step,next,there,seen,more⟩
  have results (tr last after vs) (run : args.Eval i le m tr last after vs) :
      ∃ x u y v t r, L s x u ∧ R u y v ∧ rep v last after ∧
        observed s t u ∧ observed u r v ∧ tr = Eapp t r ∧ vs = [intValue k x,intValue j y] := by
    obtain ⟨t,mid,changed,x,r,rest,h,tail,_,rfl,rfl⟩ := run
    obtain ⟨y,h',rfl⟩ := b.eval_one tail
    obtain ⟨u,v,step,next,there,seen,more⟩ := both h h'
    exact ⟨x,u,y,v,t,r,step,next,there,seen,more,rfl,rfl⟩
  refine ⟨(TestOperandComposition.pair_ready a b i xi g e le m).mpr ⟨start,?_⟩,?_,results,?_⟩
  · intro t mid changed x h
    obtain ⟨u,step,here,_⟩ := left _ _ _ _ h
    exact ⟨(second u (join x u step) mid changed here).1,frame u (join x u step) mid changed here⟩
  · intro d op safe t mid changed x r last after y h h'
    obtain ⟨u,v,step,next,_⟩ := both h h'
    exact safe x u y v step next
  · intro pre use tr last after vs run
    obtain ⟨x,u,y,v,_,_,step,next,there,_,_,_,rfl⟩ := results _ _ _ _ run
    exact use x u y v step next last after there

open LeanC.Native.Static Examples.CopyIndex

private def modified (i : Fin 3) := Copy.updated lit src dst (data i)

private theorem again : Copy.Prepared copy callee modified id (constantContext slots) :=
  Copy.prepareConstant copy callee modified id ready.admitted.writable
    (by intro i; unfold Valid; revert i; decide) (by decide)

private def ge := globalenv (Copy.linked slots.length ready.admitted)
private def writer {values : Fin 3 → Contents lit}
    (p : Copy.Prepared copy callee values id (constantContext slots)) :=
  p.operand (ctx := constantContext slots) Fin.val .nil (tempId 0) standard_tick

private def tableAt (s : Contents lit) (m : mem) :=
  Initialized ge (poolId slots.length 0) lit.source m (tempId 0) s

private def matchesState (s : Contents lit) (le : temp_env) (m : mem) :=
  tableAt s m ∧ (s = modified 2 → PTree.get (tempId slots.length) le = some (intValue .s32 2))

private def moves (s : Contents lit) (x : Int) (u : Contents lit) :=
  (copy.run s).1 = u ∧ (copy.run s).2 = x

private theorem copied {values : Fin 3 → Contents lit}
    (p : Copy.Prepared copy callee values id (constantContext slots)) (le m)
    (init : matchesState (values 2) le m) :
    (writer p).pre 2 Main.noProviders ge empty_env le m ∧
    ∀ t mid changed x, (writer p).post 2 le m t mid changed x →
      ∃ u, moves (values 2) x u ∧ matchesState u mid changed ∧ t = E0 := by
  refine ⟨⟨(Copy.initialized slots.length p.admitted).2,init.1⟩,?_⟩
  rintro t mid changed x ⟨⟨z,_,⟨silent,write,eq⟩,rfl⟩,range,held⟩
  have saved := (PTree.gss (tempId slots.length) (intValue .s32 z) le).trans (congrArg some eq)
  have written : HoldsInt _ (tempId slots.length) .s32 (copy.run (values 2)).2 :=
    ⟨result_range copy _,saved⟩
  have correct := written.unique (y := x) ⟨range,held⟩
  exact ⟨_,⟨rfl,correct⟩,⟨Copy.contents_after copy.action p.admitted.writable init.1 write,
    fun _ => saved.trans (congrArg (fun x => some (intValue .s32 x)) (p.selected 2))⟩,silent⟩

private theorem stable : (copy.run (modified 2)).1 = modified 2 := by
  funext j
  revert j
  decide

private theorem initial_state_matches {m : mem} (start : tableAt (data 2) m) :
    matchesState (data 2) (PTree.empty _) m := by
  refine ⟨start,fun eq => ?_⟩
  exact False.elim ((by decide : data 2 dst ≠ modified 2 dst) (congrFun eq dst))

/-- Two invocations of the same table writer in the very same temporary.
The first changes [2,0,1] to [2,0,2]. The second starts with that table
and returns the same value, so overwriting the saved slot is harmless. -/
theorem repeated_writer :
    let args := BinaryInteger.operands (writer ready) (writer again)
    let op : BinaryInteger .s32 .s32 .s32 := .division .quotient rfl
    ∃ m, tableAt (data 2) m ∧ args.Ready 2 Main.noProviders ge empty_env (PTree.empty _) m ∧
      op.Defined (writer ready) (writer again) 2 (PTree.empty _) m ∧
      ∀ tr last after vs, args.Eval 2 (PTree.empty _) m tr last after vs →
        vs = [intValue .s32 2,intValue .s32 2] ∧ tableAt (modified 2) after := by
  intro args op
  obtain ⟨⟨m,_,start⟩,_⟩ := Copy.initialized slots.length ready.admitted
  rw [funext changed.1] at start
  have initial := initial_state_matches start
  have effects := substitute (writer ready) (writer again) 2 Main.noProviders ge empty_env
    (PTree.empty _) m (data 2) (· = modified 2) moves moves matchesState
    (fun _ t _ => t = E0) initial (copied ready)
    (by rintro _ rfl; exact copied again)
    (fun _ _ step => step.1.symm) (by
      rintro _ rfl mid changed here t last after y run
      obtain ⟨u,step,there,_⟩ := (copied again mid changed here).2 t last after y run
      exact (there.2 (step.1.symm.trans stable)).trans (here.2 rfl).symm)
  refine ⟨m,start,effects.1,effects.2.1 op ?_,effects.2.2.2
    (fun _ _ _ vs after => vs = [intValue .s32 2,intValue .s32 2] ∧ tableAt (modified 2) after) ?_⟩
  · rintro _ _ _ _ ⟨rfl,rfl⟩ ⟨rfl,rfl⟩
    exact ⟨1,by decide,rfl⟩
  · rintro _ _ _ _ ⟨rfl,rfl⟩ ⟨rfl,rfl⟩ _ _ state
    exact ⟨rfl,stable ▸ state.1⟩

private def divide : BinaryInteger .s32 .s32 .s32 := .division .quotient rfl

private theorem paid :
    CExpr.ResourceProof (constantContext slots)
      (divide.source (writer ready).source (writer again).source) :=
  CExpr.fixedResources (fun _ => ⟨rfl,rfl⟩)

/-- At the specific input 2, the two actual calls supply the checked
division. This input restriction matters since zero would give 0 / 0. -/
theorem repeated_execution (fn : function) (k : cont) :
    let quotient := certifyBinaryIn divide (writer ready) (writer again) paid (tempId 2)
      (fun _ => standard_tick _)
    ∃ m, tableAt (data 2) m ∧
      let start := state.State fn quotient.code k empty_env (PTree.empty _) m
      Total Main.noProviders ge start fun xs last =>
        Budget start xs last (quotient.steps.val 2) 0 0 ∧ events xs = E0 ∧
        ∃ out after, last = .State fn .Sskip k empty_env out after ∧
          tableAt (modified 2) after ∧ PTree.get (tempId 2) out = some (intValue .s32 1) := by
  intro quotient
  obtain ⟨m,start,readyPair,defined,_⟩ := repeated_writer
  refine ⟨m,start,?_⟩
  apply Total.weaken (quotient.guarantees 2 Main.noProviders ge fn k empty_env (PTree.empty _) m
    ⟨readyPair,defined⟩)
  rintro xs last ⟨⟨out,after,done,t,mid,changed,x,r,other,y,z,left,right,ok,_,tr,rfl⟩,budget,_⟩
  have initial := initial_state_matches start
  obtain ⟨_,⟨rfl,rfl⟩,here,rfl⟩ := (copied ready _ _ initial).2 _ _ _ _ left
  obtain ⟨_,⟨rfl,rfl⟩,there,rfl⟩ := (copied again _ _ here).2 _ _ _ _ right
  have value : z = 1 := ok.2
  subst z
  exact ⟨budget,tr,_,after,done,stable ▸ there.1,PTree.gss _ _ _⟩

end TestOperandSubstitution

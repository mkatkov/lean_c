import LeanC.Native.StaticConstruction
import LeanC.Native.CertifiedCall
import LeanC.Native.HeapAssignment
import LeanC.CallIndex
import LeanC.Native.ArrayConstruction
import LeanC.Native.EffectfulIndex
import LeanC.Native.CallFrame

namespace LeanC.Native.Aggregate.ArrayAccess.PreparedCall
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall
open LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S : Type} [IsCType S] {d : ScalarDecl} {n : Nat}
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {values : I → Fin n → Option Int} {value : I → Int}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y} {index : I → Fin n}
    {access : ArrayAccess d base source path u' tag v ds}

def assign (h : access.PreparedCall ctx values tree bindings x callee body index value)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  certifyArrayAfterIn access.lower.property
    (h.call.operand size extras (tempId (scope.length+1)) tick) h.resources (tempId scope.length)
    (fun i _ m tr mid after j z => tr = E0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
      IntegerMatches ((bindings i).inScope scope) mid ∧ j = index i ∧ z = value i)
    (fun _ => tick _) access.small access.selected

variable (h : access.PreparedCall ctx values tree bindings x callee body index value)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]

/-- The caller establishes the selected cell in its initial memory. The
callee proof transports that fact to the actual memory of the load. -/
theorem ready (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i : I} {g e le m} (xi : ExternalCalls)
    (link : Resolves g e (tempId (scope.length+1)) (.Internal (fn body)) [intType k] (intType r))
    (matched : IntegerMatches ((bindings i).inScope scope) le)
    (init : ArrayEntry base.toNat (root u' tag v ds) access.lower.val.1 access.lower.val.2.2
      d (index i) (value i) g e m) :
    (h.assign size extras tick).entry i xi g e le m := by
  refine ⟨⟨link,matched⟩,?_⟩
  intro tr mid after z run
  obtain ⟨silent,same,kept,result⟩ := h.call.observed size extras tick _ run
  exact ⟨index i,result.trans (h.selected i),value i,⟨silent,same,kept,rfl,rfl⟩,init.unchanged same⟩

theorem covered (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) : (h.assign size extras tick).Covered := by
  obtain ⟨e,m,alloc,link⟩ := access.callFrame body
  refine ⟨h.read.domain,?_⟩
  intro i
  obtain ⟨next,_,_,_,_,cells⟩ := access.initializedIn rfl alloc _ (h.read.valid i)
  exact ⟨Main.noProviders,_,e,_,next,h.ready size extras tick _ link
    ((bindings i).initialized scope) (cells _ _ (h.read.selected i))⟩

end LeanC.Native.Aggregate.ArrayAccess.PreparedCall

namespace LeanC.Native.Static.Copy
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (zOfInt)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    (lit : CheckedStaticLiteral) (src dst pick : Fin lit.source.count)

def fn (id : ident) := Main.functionOf [] (.Ssequence
    (.Sassign (indexCode id lit.source dst) (indexCode id lit.source src))
    (.Sreturn (some (.Ecast (indexCode id lit.source pick) (intType .s32)))))

def written (values : Fin lit.source.count → Int) (b : block) (m after : mem) :=
  Mem.store (chunk (literalKind lit.source.form)) m b (zOfInt (offset lit.source dst.val))
    (intValue (literalKind lit.source.form) (values src)) = some after

def outcome (values : I → Fin lit.source.count → Int) (index : I → Fin lit.source.count)
    (b : block) (i : I) (m : mem) : ReturnPost :=
  fun tr v after => tr = E0 ∧ written lit src dst (values i) b m after ∧
    v = intValue .s32 (index i).val

def bodyCost {rs : List Type} (rules : Rules rs) (tick : RStore rs) :=
  rules.seq tick (sequenceCost rules tick tick tick)

namespace Prepared
variable {lit : CheckedStaticLiteral} {src dst pick : Fin lit.source.count} {callee : Callee scope}
    {values : I → Fin lit.source.count → Int} {index : I → Fin lit.source.count}
    (h : Prepared lit src dst pick callee values index ctx)

include h in
theorem returns (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    {n : Nat} (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i : I} {ge id m b} (init : Initialized ge id lit.source m b (values i)) (xi : ExternalCalls) :
    Returns (required extras) (withExtras (bodyCost standard oneStepCosts) (bodyCost extras ctx.store))
      n xi ge (.Internal (fn lit src dst pick id)) [] m (outcome lit src dst values index b i m) := by
  let bodyPost : Post := fun tr _ after => tr = E0 ∧ written lit src dst (values i) b m after ∧
    Initialized ge id lit.source after b (updated lit src dst (values i))
  apply Returns.afterStatement (post := bodyPost) (bound := withExtras oneStepCosts ctx.store) tick
  · intro f c
    let le := create_undef_temps []
    have arg := (index_current (le := le) lit init (PTree.gempty _ _) src rfl
      (integerLiteral_exact .u64 src.val)).2.2
    obtain ⟨unsigned,loc,_⟩ := index_current (le := le) lit init (PTree.gempty _ _) dst rfl
      (integerLiteral_exact .u64 dst.val)
    obtain ⟨after,write,next⟩ := init.store h.writable dst (init.range src)
    have cast := int_cast _ (literalKind lit.source.form) (init.range src) m
    rw [convert_preserves (init.range src)] at cast
    have step := Heap.assign_step loc (element_layout ge.genv_cenv (literalKind lit.source.form) 0).mode
      arg cast (after := after) (by rw [unsigned]; exact write) xi f c
    exact Executes.store (ctx := ctx) (extras := extras) write step ⟨rfl,write,next⟩ n
  · rintro _ le after ⟨rfl,write,next⟩
    have val := (index_current (le := le) lit next (PTree.gempty _ _) pick rfl
      (integerLiteral_exact .u64 pick.val)).2.2
    have cast := int_cast _ .s32 (next.range pick) after
    rw [h.selected i] at cast
    have final := int_cast .s32 .s32 (h.indexRange i) after
    rw [convert_preserves (h.indexRange i)] at final
    exact ⟨_,_,cast_exact (intType .s32) val cast,final,rfl,write,rfl⟩

variable (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)

def invoke (h : Prepared lit src dst pick callee values index ctx) :=
  let id := poolId scope.length 1
  let table := poolId scope.length 0
  certifyNullaryIn ctx extras size (IntegerCall.symbols callee.toNat id)
    (contract lit src dst pick) id (tempId scope.length) callee rfl h.invocation
    (.Internal (fn lit src dst pick table)) (IntegerCall.named _ _) rfl
    (bodyCost standard oneStepCosts) (bodyCost extras ctx.store)
    (fun i _ ge m => Initialized ge table lit.source m b (values i))
    (outcome lit src dst values index b) (fun _ => tick _)
    (fun _ xi _ _ init => h.returns extras (tick _) init xi)
    (by rintro i _ _ _ _ ⟨_,_,eq⟩; exact ⟨_,h.indexRange i,eq⟩)

def operand (h : Prepared lit src dst pick callee values index ctx) :=
  Argument.scalar (d := .integer (.fixed .s32)) (ctx := ctx) (extras := extras) (size := size)
    (extra := (invocationContext ctx extras (bodyCost extras ctx.store)).store)
    (tempId scope.length) (h.invoke size extras b tick)
    (by rintro _ _ _ _ _ _ ⟨z,range,_,rfl⟩; exact ⟨z,range,PTree.gss _ _ _⟩)

def assign (h : Prepared lit src dst pick callee values index ctx)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
      by exact standard_tick) :=
  certifyStaticAfterIn (lit.expr (ScopedDraft scope)) lit (h.operand size extras b tick)
    (poolId scope.length 0) (tempId scope.length) (fun _ => tick _) (resolve_original lit _)
    h.resources (fun i _ m tr _ after j z =>
      tr = E0 ∧ written lit src dst (values i) b m after ∧ j = index i ∧
      z = result lit src dst values index i)

/-- The callee and the consumer see the same block. No preservation
assumption is made about the contents at the selected position. -/
theorem ready {i : I} {ge e le m} (xi : ExternalCalls)
    (link : Resolves ge e (poolId scope.length 1)
      (.Internal (fn lit src dst pick (poolId scope.length 0))) [] (intType .s32))
    (visible : PTree.get (poolId scope.length 0) e = none)
    (init : Initialized ge (poolId scope.length 0) lit.source m b (values i)) :
    (h.assign size extras b tick).entry i xi ge e le m := by
  refine ⟨⟨link,init⟩,?_⟩
  rintro tr mid after z ⟨⟨x,_,⟨silent,write,eq⟩,rfl⟩,range,held⟩
  have ok : HoldsInt (PTree.set (tempId scope.length) (intValue .s32 x) le)
      (tempId scope.length) .s32 (index i).val :=
    ⟨h.indexRange i,(PTree.gss _ _ _).trans (congrArg some eq)⟩
  obtain ⟨other,store,next⟩ := init.store h.writable dst (init.range src)
  cases Option.some.inj (store.symm.trans write)
  exact ⟨index i,(ok.unique (y := z) ⟨range,held⟩).symm,b,_,next,visible,silent,write,rfl,rfl⟩

/-- A single caller image supplies both global definitions for all inputs. -/
def linked (slots : Nat) (lit : CheckedStaticLiteral) (src dst pick : Fin lit.source.count) : program :=
  let id := poolId slots 0
  let f := poolId slots 1
  ⟨[(id,.Gvar (global lit.source)),(f,.Gfun (.Internal (fn lit src dst pick id)))],
    [],f,[],PTree.empty _,rfl⟩

theorem initialized (slots : Nat) (lit : CheckedStaticLiteral) (src dst pick : Fin lit.source.count) :
    let p := linked slots lit src dst pick
    let ge := globalenv p
    (∃ m, Genv.init_mem (image p) = some m ∧
      Initialized ge (poolId slots 0) lit.source m (tempId 0)) ∧
    Resolves ge empty_env (poolId slots 1) (.Internal (fn lit src dst pick (poolId slots 0)))
      [] (intType .s32) := by
  intro p ge
  let table := PTree.set (poolId slots 0) (tempId 0) (PTree.empty ident)
  refine ⟨?_,rfl,PTree.gempty _ _,tempId 1,PTree.gss _ (tempId 1) table,rfl⟩
  have diff : poolId slots 0 ≠ poolId slots 1 := fun eq => Nat.zero_ne_one (poolId_injective eq)
  have installed : Installed p (poolId slots 0) lit.source := by
    apply CompCert4Lean.Common.AST.prog_defmap_norepet _ _ (image p) _ _
    · exact .cons _ (by change poolId slots 0 ∉ [poolId slots 1]; simp [diff]) (.cons _ List.not_mem_nil (.nil _))
    · exact .head _
  obtain ⟨m,init⟩ := init_exists p (by
    intro id v here
    cases here with
    | head => exact ⟨lit.source,rfl⟩
    | tail _ later => cases later with
      | tail _ last => cases last)
  obtain ⟨b,ready⟩ := global_initialized installed init
  have sym : Genv.find_symbol ge.genv_genv (poolId slots 0) = some (tempId 0) :=
    (PTree.gso (tempId 1) table diff).trans (PTree.gss _ _ _)
  cases Option.some.inj (ready.symbol.symm.trans sym)
  exact ⟨m,init,ready⟩

theorem covered (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) : (h.assign size extras (tempId 0) tick).Covered := by
  obtain ⟨⟨m,_,live⟩,link⟩ := initialized scope.length lit src dst pick
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨next,ready⟩ := live.fill h.writable (values i) (h.valid i)
  exact ⟨Main.noProviders,_,empty_env,PTree.empty _,next,
    h.ready size extras _ tick _ link (PTree.gempty _ _) ready⟩

/-- The source result and the complete table after execution, for every
matching entry state. The existing global is reused, with no fresh bytes. -/
theorem implements {i : I} {ge e m} (xi : ExternalCalls) (f : function) (c : cont) (le : temp_env)
    (link : Resolves ge e (poolId scope.length 1)
      (.Internal (fn lit src dst pick (poolId scope.length 0))) [] (intType .s32))
    (visible : PTree.get (poolId scope.length 0) e = none)
    (init : Initialized ge (poolId scope.length 0) lit.source m b (values i)) :
    let op := h.assign size extras b tick
    let start := state.State f op.code c e le m
    Total xi ge start fun xs last =>
      let z := result lit src dst values index i
      let out := PTree.set (tempId scope.length) (intValue lit.source.element.kind z) le
      (∃ after, last = .State f .Sskip c e out after ∧ written lit src dst (values i) b m after ∧
        Initialized ge (poolId scope.length 0) lit.source after b (updated lit src dst (values i))) ∧
      HoldsInt out (tempId scope.length) lit.source.element.kind z ∧ events xs = E0 ∧
      Budget start xs last 10 0 0 ∧
      extras.Holds (Index.context (h.operand size extras b tick)).store (size i) start xs last := by
  intro op start
  apply Total.weaken (op.guarantees i xi ge f c e le m (h.ready size extras b tick xi link visible init))
  rintro xs last ⟨⟨_,after,done,_,_,_,⟨⟨_,_,_,rfl⟩,_,_⟩,⟨silent,write,rfl,rfl⟩,range,rfl,_⟩,budget,more⟩
  obtain ⟨_,store,next⟩ := init.store h.writable dst (init.range src)
  cases Option.some.inj (store.symm.trans write)
  erw [PTree.set2] at done
  exact ⟨⟨_,done,write,next⟩,⟨range,PTree.gss _ _ _⟩,silent,budget,more⟩

end Prepared
end LeanC.Native.Static.Copy

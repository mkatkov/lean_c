import LeanC.PackedCall
import LeanC.Native.PackedReload
import LeanC.Native.CallFrame
import LeanC.Native.OperandUse

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {dst : IntKind} {w : Nat}
    {field : FieldAccess base source path u' tag v ds (.sliceRead dst w)}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y raw : I → Int} {callee : Callee scope k r} {body : Body k r x y}

/-- A pure integer callee preserves the initialized carrier and the
permission required by the following read-modify-write. -/
theorem preserveCarrier {b off bf ge e m changed} {prior : Int}
    (ready : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead dst w) prior ge e m b off bf)
    (writable : Mem.valid_access m (readChunk (.sliceRead dst w)) b (zOfInt off) .Writable)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m changed) :
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead dst w) prior ge e changed b off bf ∧
      Mem.valid_access changed (readChunk (.sliceRead dst w)) b (zOfInt off) .Writable := by
  obtain ⟨layout,range,bound,coord,loaded⟩ := ready
  refine ⟨⟨layout,range,bound,coord,Mem.load_unchanged_on _ _ _ _ _ _ _ same ?_ loaded⟩,?_,writable.2⟩
  · exact fun byte within => Mem.perm_valid_block _ _ _ _ _ (writable.1 byte within)
  · intro byte within
    have perm := writable.1 byte within
    have valid := Mem.perm_valid_block _ _ _ _ _ perm
    exact (same.unchanged_on_perm _ _ _ _ valid valid).mp perm

namespace PreparedCallUpdate
variable (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports storeHistory extras ctx.store]

def assignAt (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (id : CompCert4Lean.Common.AST.ident) (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras id tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :=
  (h.call.operand size extras id tick).thenUse source h.resources
    (.Sassign field.lower.val.2.2) oneStepCosts
    (fun src write => PathCorrect base src path u' tag v ds field.lower.val.1 field.lower.val.2 ∧
      readable field.lower.val.2.1 = some (.sliceRead dst w) ∧
      FitsPointer field.lower.val.1 (annotation (root u' tag v ds)) ∧
      write = statement.Sassign field.lower.val.2.2)
    ⟨field.lower.property,field.readable_field,field.small,rfl⟩
    (fun i _ ge e _ m => field.Writable (raw i) ge e m (blocks i))
    y
    (fun i => updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      dst w (y i) (blocks i))
    tick limits (by
      rintro i xi ge fn cont e le m ⟨_,_,ready,writable⟩ tr mid changed z out range _ _ _
      obtain ⟨_,same,_,eq⟩ := h.call.observed size extras tick _ out
      obtain ⟨init,valid⟩ := preserveCarrier (field := field) ready writable same
      refine ⟨eq,?_⟩
      rw [← eq]
      exact bitUpdateStep ctx extras (size i) field.lower.property field.small field.readable_field
        init valid (src := r) rfl range (temp_exact _ out.2.2) xi fn cont)

def assign (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :=
  h.assignAt size extras (tempId (scope.length+1)) blocks tick limits

/-- Sequencing closed frames reuses the maximum of their peaks. -/
private theorem released (t u a b : Nat) :
    sequenceCost standard oneStepCosts
      (Resource.costs ⟨fun _ => t⟩ ⟨fun _ => a⟩ CResource.zero)
      (Resource.costs ⟨fun _ => u⟩ ⟨fun _ => b⟩ CResource.zero) =
    Resource.costs ⟨fun _ => t + u + 2⟩ ⟨fun _ => max a b⟩ CResource.zero := by
  change Resource.costs ⟨fun _ => 1 + (t + (1 + u))⟩
    ⟨fun _ => max 0 (0 + max a (0 + max 0 (0 + b)))⟩ CResource.zero = _
  rw [show 1 + (t + (1 + u)) = t + u + 2 by omega]
  simp only [Nat.zero_add,Nat.zero_max]

theorem bounds (id : CompCert4Lean.Common.AST.ident) (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : (h.call.operand size extras id tick).KeepsLimits) :
    (h.assignAt size extras id blocks tick limits).bounds =
      Resource.costs ⟨fun _ => maxTests tree + 10⟩ ⟨fun _ => bytes k⟩ CResource.zero := by
  have invoke : invocationCost standard oneStepCosts (costsFor (parameterBytes [k])) =
      Resource.costs ⟨fun _ => 4⟩ ⟨fun _ => bytes k⟩ CResource.zero := by
    change Resource.costs ⟨fun _ => 4⟩
      ⟨fun _ => max 0 (0 + max (bytes k + 0) (0 + 0))⟩ CResource.zero = _
    simp only [Nat.zero_add,Nat.zero_max,Nat.max_zero,Nat.add_zero]
  change sequenceCost standard oneStepCosts
    (sequenceCost standard oneStepCosts (controlCosts tree)
      (invocationCost standard oneStepCosts (costsFor (parameterBytes [k])))) oneStepCosts = _
  rw [invoke]
  erw [released (maxTests tree + 1) 4 0 (bytes k),released _ 1 _ 0]
  simp only [Nat.zero_max,Nat.max_zero]

theorem covered
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras (fun _ =>
      (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock) tick limits).Covered := by
  obtain ⟨e,m,alloc,link⟩ := field.callFrame body
  refine ⟨h.call.arg.domain,fun i => ?_⟩
  obtain ⟨off,bf,after,_,_,ready,valid⟩ :=
    initialize_writable_field field.lower.property field.small field.readable_field rfl alloc
      (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl (h.initialized i)
  exact ⟨Main.noProviders,_,e,_,after,⟨link,(bindings i).initialized scope⟩,off,bf,ready,valid⟩

theorem effect (id : CompCert4Lean.Common.AST.ident) (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : (h.call.operand size extras id tick).KeepsLimits) :
    let op := h.assignAt size extras id blocks tick limits
    ∀ i xi ge e le m, op.entry i xi ge e le m →
      ∀ tr mid changed, op.effects i le m tr mid changed →
        field.Updated raw y bindings blocks i ge e m tr mid changed := by
  intro op
  rintro i xi ge e le m ⟨_,off,bf,init,writable⟩ tr mid changed
    ⟨_,_,_,prepared,rfl,called,put⟩
  obtain ⟨rfl,same,temps,_⟩ := h.call.observed size extras tick _ called
  obtain ⟨ready,perm⟩ := preserveCarrier (field := field) init writable same
  obtain ⟨store,live⟩ := Writable.after (field := field) ⟨_,_,ready,perm⟩ put
  rw [put.1]
  exact ⟨rfl,put.2.1.symm ▸ temps,⟨prepared,same,store⟩,live⟩

/-- The call may allocate and release its own frame. Its return leaves
the caller's carrier and integer inputs available for the next use. -/
theorem updates
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    let blocks := fun _ : I => (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock
    field.Updates raw y bindings blocks (h.assign size extras blocks tick limits) := by
  intro blocks
  refine ⟨h.covered size extras tick limits,h.initialized,fun _ _ _ _ _ _ ready => ready.2,?_⟩
  exact h.effect size extras _ blocks tick limits

def storeReload (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (checked : h.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  (h.updates size extras tick limits).readAs (field.sameCarrier field rfl rfl) checked
    (h.reload checked.second) tick keeps

namespace ThenCall
variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}
    {sz' : CIntSize} {sg' : Bool} {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {arg : Control b} {p q : IntKind} {z result : I → Int}
    {ref : Callee scope p q} {fn : Body p q z result}
    {first : field.PreparedCallUpdate ctx raw tree bindings x callee body}
    {second : Prepared ctx arg bindings z ref fn}
    (h : first.ThenCall other second)
    [Supports (frameHistory (bytes p)) extras ctx.store]

def blocks (h : first.ThenCall other second) (_ : I) :=
  (h.linked.initial field.layouts).nextblock

variable (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits)
    (two : (second.operand size extras (tempId (scope.length+1)) tick).KeepsLimits)

def beginAt (h : first.ThenCall other second) :=
  (first.assignAt size extras (Together.firstId scope callee.toNat ref.toNat) h.blocks tick one).withLinks
    h.linked.Links

omit [Supports (frameHistory (bytes p)) extras ctx.store] in
theorem ready :
    field.Updates raw y bindings h.blocks (h.beginAt size extras tick one) := by
  refine ⟨⟨first.call.arg.domain,?_⟩,first.initialized,fun _ _ _ _ _ _ start => start.1.2,?_⟩
  · intro i
    obtain ⟨e,m,alloc,links⟩ := field.callsFrame h.linked
    have envEq : (globalenv (h.linked.linked field.layouts)).genv_cenv = field.lower.val.1 := by
      unfold Together.linked
      by_cases eq : callee.toNat = ref.toNat
      · erw [ite_eq_left eq]
        rfl
      · erw [ite_eq_right eq]
        rfl
    obtain ⟨off,bf,after,_,_,init,perm⟩ :=
      initialize_writable_field field.lower.property field.small field.readable_field envEq alloc
        (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl (first.initialized i)
    exact ⟨Main.noProviders,_,e,_,after,
      ⟨⟨links.1,(bindings i).initialized scope⟩,off,bf,init,perm⟩,links⟩
  · intro i xi ge e le m start
    exact first.effect size extras _ h.blocks tick one i xi ge e le m start.1

def finish (h : first.ThenCall other second) :=
  h.follow.assign size extras h.blocks tick two

/-- The second frame starts after the preceding store. The source
slot compatibility proof supplies linkage for the second call. -/
def deliver (h : first.ThenCall other second)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (two : (second.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  let effect := h.ready size extras tick one
  Certified.sequence h.resources (h.beginAt size extras tick one) (h.finish size extras tick two)
    effect.covered (by
      intro i xi ge e le m pre tr mid changed post
      obtain ⟨_,temps,_,live⟩ := effect.advance i xi ge e le m pre tr mid changed post
      exact ⟨⟨pre.2.2,temps⟩,h.carrier.writable live⟩)
    tick keeps

/-- The actual Clight stores have a call frame between them. In
particular, the second operand cannot use the entry carrier by mistake. -/
theorem implements (h : first.ThenCall other second)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (two : (second.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let intermediate := field.updated raw y
    let final := other.updated intermediate result
    let program := h.deliver size extras tick one two keeps
    ∀ i xi ge f c e le m, (h.beginAt size extras tick one).entry i xi ge e le m →
      let start := state.State f program.val c e le m
      Total xi ge start fun xs last =>
        (∃ prepared changed again after out, last = .State f .Sskip c e out after ∧
          Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
          Mem.store (readChunk (.sliceRead dst w)) prepared (h.blocks i) (zOfInt field.point.1)
            (Aggregate.carrier (.sliceRead dst w) (intermediate i)) = some changed ∧
          Mem.unchanged_on (fun b _ => Mem.valid_block changed b) changed again ∧
          Mem.store (readChunk (.sliceRead j n)) again (h.blocks i) (zOfInt other.point.1)
            (Aggregate.carrier (.sliceRead j n) (final i)) = some after ∧
          other.Writable (final i) ge e after (h.blocks i) ∧
          IntegerMatches ((bindings i).inScope scope) out) ∧
        events xs = CompCert4Lean.Common.Events.E0 ∧
        Budget start xs last (maxTests tree + maxTests arg + 22) (max (bytes k) (bytes p)) 0 ∧
        extras.Holds ctx.store (size i) start xs last := by
  intro intermediate final program i xi ge f c e le m pre start
  apply Total.weaken (program.property.2.2.2.2.2 i xi ge f c e le m pre)
  rintro xs last ⟨⟨out,after,done,t,u,mid,changed,tr,lhs,rhs⟩,cost⟩
  obtain ⟨rfl,temps,⟨prepared,unchanged,stored⟩,live⟩ :=
    (h.ready size extras tick one).advance i xi ge e le m pre t mid changed lhs
  obtain ⟨rfl,ints,⟨again,preserved,put⟩,ok⟩ :=
    h.follow.effect size extras (tempId (scope.length+1)) h.blocks tick two i xi ge e mid changed
      ⟨⟨pre.2.2,temps⟩,h.carrier.writable live⟩ u out after rhs
  have bounds :
      sequenceCost standard oneStepCosts
        (withExtras (h.beginAt size extras tick one).bounds .nil)
        (withExtras (h.finish size extras tick two).bounds .nil) =
      Resource.costs ⟨fun _ => maxTests tree + maxTests arg + 22⟩
        ⟨fun _ => max (bytes k) (bytes p)⟩ CResource.zero := by
    unfold beginAt finish Certified.withLinks assign
    dsimp only
    erw [first.bounds size extras _ h.blocks tick one,h.follow.bounds size extras _ h.blocks tick two]
    erw [released (maxTests tree + 10) (maxTests arg + 10) (bytes k) (bytes p)]
    rw [show maxTests tree + 10 + (maxTests arg + 10) + 2 = maxTests tree + maxTests arg + 22 by omega]
  have actual := (congrArg (fun charges =>
    (required extras).Holds (withExtras charges ctx.store) (size i) start xs last) bounds).mp cost
  obtain ⟨time,space,extra⟩ := actual
  exact ⟨⟨_,_,_,_,_,done,unchanged,stored,preserved,put,ok,ints⟩,tr,
    ⟨time,space.space,space.exit⟩,extra⟩

end ThenCall

end PreparedCallUpdate
end LeanC.Native.Aggregate.FieldAccess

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
    {x y raw current : I → Int} {callee : Callee scope k r} {body : Body k r x y}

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
  let write := bitAssignment field.lower.property field.small field.readable_field
  (h.call.operand size extras id tick).thenUse source h.resources write.val oneStepCosts
    (fun src code => PathCorrect base src path u' tag v ds field.lower.val.1 field.lower.val.2 ∧
      readable field.lower.val.2.1 = some (.sliceRead dst w) ∧
      FitsPointer field.lower.val.1 (annotation (root u' tag v ds)) ∧
      code = statement.Sassign field.lower.val.2.2)
    write.property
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

theorem bounds (id : CompCert4Lean.Common.AST.ident) (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : (h.call.operand size extras id tick).KeepsLimits) :
    (h.assignAt size extras id blocks tick limits).bounds =
      Resource.costs ⟨fun _ => maxTests tree + 10⟩ ⟨fun _ => bytes k⟩ CResource.zero := by
  change sequenceCost standard oneStepCosts
    (sequenceCost standard oneStepCosts (controlCosts tree)
      (invocationCost standard oneStepCosts (costsFor (parameterBytes [k])))) oneStepCosts = _
  rw [invokeBounds]
  erw [released (maxTests tree + 1) 4 0 (bytes k),released _ 1 _ 0]
  simp only [Nat.zero_max,Nat.max_zero]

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
  refine ⟨?_,h.initialized,fun _ _ _ _ _ _ ready => ready.2,h.effect size extras _ blocks tick limits⟩
  intro _ _ _ _ _ _ _ _ use
  refine ⟨h.call.arg.domain,fun i => ?_⟩
  obtain ⟨e,m,alloc,link⟩ := field.callFrame body
  obtain ⟨after,init,prior⟩ := use.initialize i rfl alloc (h.initialized i)
  exact ⟨Main.noProviders,_,e,_,after,⟨⟨link,(bindings i).initialized scope⟩,init⟩,prior⟩

theorem covered
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras (fun _ =>
      (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock) tick limits).Covered :=
  (h.updates size extras tick limits).covered

def storeReload (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (checked : h.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  (h.updates size extras tick limits).readAs (.same (field.sameCarrier field rfl rfl)) checked
    (h.reload checked.second) tick keeps

section
variable {p q : IntKind} {z result : I → Int}
    {ref : Callee scope p q} {fn : Body p q z result}
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (pair : Compatible callee body ref fn)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits)

def linkedStart (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (pair : Compatible callee body ref fn) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits) :=
  (first.assignAt size extras (Together.firstId scope callee.toNat ref.toNat)
    (fun _ => (pair.initial field.layouts).nextblock) tick one).withLinks pair.Links

theorem linkedUpdates :
    field.Updates raw y bindings (fun _ => (pair.initial field.layouts).nextblock)
      (first.linkedStart size extras pair tick one) := by
  refine ⟨?_,first.initialized,fun _ _ _ _ _ _ start => start.1.2,?_⟩
  · intro _ _ _ _ _ _ _ _ carrier
    refine ⟨first.call.arg.domain,fun i => ?_⟩
    obtain ⟨e,m,alloc,links⟩ := field.callsFrame pair
    have envEq : (globalenv (pair.linked field.layouts)).genv_cenv = field.lower.val.1 := by
      unfold Compatible.linked
      by_cases eq : callee.toNat = ref.toNat
      · erw [ite_eq_left eq]
        rfl
      · erw [ite_eq_right eq]
        rfl
    obtain ⟨after,init,prior⟩ := carrier.initialize i envEq alloc (first.initialized i)
    exact ⟨Main.noProviders,_,e,_,after,
      ⟨⟨⟨links.1,(bindings i).initialized scope⟩,init⟩,links⟩,prior⟩
  · intro i xi ge e le m start
    exact first.effect size extras _ (fun _ => (pair.initial field.layouts).nextblock) tick one i xi ge e le m start.1

end

namespace ThenCall
variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}
    {sz' : CIntSize} {sg' : Bool} {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {arg : Control b} {p q : IntKind} {z result : I → Int}
    {ref : Callee scope p q} {fn : Body p q z result}
    {first : field.PreparedCallUpdate ctx raw tree bindings x callee body}
    {second : Prepared ctx arg bindings z ref fn}
    (h : first.ThenCall other second current)
    [Supports (frameHistory (bytes p)) extras ctx.store]

def blocks (h : first.ThenCall other second current) (_ : I) :=
  (h.linked.initial field.layouts).nextblock

variable (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits)
    (two : (second.operand size extras (tempId (scope.length+1)) tick).KeepsLimits)

def beginAt (h : first.ThenCall other second current) :=
  first.linkedStart size extras (ref := ref) (fn := fn) h.linked tick one

omit [Supports (frameHistory (bytes p)) extras ctx.store] in
theorem ready :
    field.Updates raw y bindings h.blocks (h.beginAt size extras tick one) := by
  exact first.linkedUpdates size extras (ref := ref) (fn := fn) h.linked tick one

def finish (h : first.ThenCall other second current) :=
  h.follow.assign size extras h.blocks tick two

/-- The second frame starts after the preceding store. The source
slot compatibility proof supplies linkage for the second call. -/
def deliver (h : first.ThenCall other second current)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (two : (second.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  let effect := h.ready size extras tick one
  Certified.sequence h.resources (h.carrier.start (h.beginAt size extras tick one) h.blocks)
    (h.finish size extras tick two) (effect.coveredAt h.carrier) (by
      intro i xi ge e le m pre tr mid changed post
      have updated := effect.advance i xi ge e le m pre.1 tr mid changed post
      exact ⟨⟨pre.1.2.2,updated.2.1⟩,h.carrier.writable pre.2 updated⟩)
    tick keeps

/-- The actual Clight stores have a call frame between them. In
particular, the second operand cannot use the entry carrier by mistake. -/
theorem implements (h : first.ThenCall other second current)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (two : (second.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    let intermediate := field.updated raw y
    let final := other.updated current result
    let program := h.deliver size extras tick one two keeps
    ∀ i xi ge f c e le m, (h.carrier.start (h.beginAt size extras tick one) h.blocks).entry i xi ge e le m →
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
          (field.Separate other → field.Writable (intermediate i) ge e after (h.blocks i)) ∧
          IntegerMatches ((bindings i).inScope scope) out) ∧
        events xs = CompCert4Lean.Common.Events.E0 ∧
        Budget start xs last (maxTests tree + maxTests arg + 22) (max (bytes k) (bytes p)) 0 ∧
        extras.Holds ctx.store (size i) start xs last := by
  intro intermediate final program i xi ge f c e le m pre start
  apply Total.weaken (program.property.2.2.2.2.2 i xi ge f c e le m pre)
  rintro xs last ⟨⟨out,after,done,t,u,mid,changed,tr,lhs,rhs⟩,cost⟩
  have updated := (h.ready size extras tick one).advance i xi ge e le m pre.1 t mid changed lhs
  have secondReady := h.carrier.writable pre.2 updated
  obtain ⟨rfl,temps,⟨prepared,unchanged,stored⟩,live⟩ := updated
  obtain ⟨rfl,ints,⟨again,preserved,put⟩,ok⟩ :=
    h.follow.effect size extras (tempId (scope.length+1)) h.blocks tick two i xi ge e mid changed
      ⟨⟨pre.1.2.2,temps⟩,secondReady⟩ u out after rhs
  have bounds :
      sequenceCost standard oneStepCosts
        (withExtras (h.beginAt size extras tick one).bounds .nil)
        (withExtras (h.finish size extras tick two).bounds .nil) =
      Resource.costs ⟨fun _ => maxTests tree + maxTests arg + 22⟩
        ⟨fun _ => max (bytes k) (bytes p)⟩ CResource.zero := by
    unfold beginAt finish linkedStart Certified.withLinks Certified.withEntry assign
    dsimp only
    erw [first.bounds size extras _ h.blocks tick one,h.follow.bounds size extras _ h.blocks tick two]
    erw [released (maxTests tree + 10) (maxTests arg + 10) (bytes k) (bytes p)]
    rw [show maxTests tree + 10 + (maxTests arg + 10) + 2 = maxTests tree + maxTests arg + 22 by omega]
  have actual := (congrArg (fun charges =>
    (required extras).Holds (withExtras charges ctx.store) (size i) start xs last) bounds).mp cost
  obtain ⟨time,space,extra⟩ := actual
  exact ⟨⟨_,_,_,_,_,done,unchanged,stored,preserved,put,ok,
    fun apart => apart.symm.preserved (live.unchanged preserved) put,ints⟩,tr,
    ⟨time,space.space,space.exit⟩,extra⟩

end ThenCall

end PreparedCallUpdate

namespace ReadCall

variable {steps : List Nat} {j : IntKind} {n : Nat}
    {sz' : CIntSize} {sg' : Bool} {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {input : FieldAccess base b steps u' tag v ds (.sliceRead j n)}
    {p q : IntKind} {z result : I → Int} {ref : Callee scope p q} {fn : Body p q z result}
    {left : Option (StoreRhs scope)}
    (h : field.ReadCall ctx raw y left input ref fn current)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store]

/-- Fix the destination, stored value and input path. The actual
entry memory determines the argument even if the two certificates
specify different initial words or use different consumer functions. -/
theorem argument_unique {raw' current' z' result' : I → Int}
    {p' q' : IntKind} {ref' : Callee scope p' q'} {fn' : Body p' q' z' result'}
    (h : field.ReadCall ctx raw y left input ref fn current)
    (other : field.ReadCall ctx raw' y left input ref' fn' current')
    {i : I} {ge e m block}
    (one : field.Writable (raw i) ge e m block) (two : field.Writable (raw' i) ge e m block)
    (a : field.Prior input (current i) ge e m block)
    (b : field.Prior input (current' i) ge e m block) : z i = z' i := by
  have eq := h.carrier.unique other.carrier (by unfold updated; rw [one.unique two]) a b
  have read := h.read.read i
  rw [eq] at read
  exact Option.some.inj (read.symm.trans (other.read.read i))

theorem exactRead : ReadResult size extras (h.read.assign size extras) z := by
  rintro i le m tr last after ⟨quiet,same,_,range,eq,_⟩
  change InRange (bitResultKind j n) (z i) at range
  change last = CompCert4Lean.Lib.Maps.PTree.set (tempId scope.length)
    (intValue (bitResultKind j n) (z i)) le at eq
  rw [h.kind] at range eq
  exact ⟨quiet,same,range,eq⟩

def Limits (h : field.ReadCall ctx raw y left input ref fn current) :=
  ∀ n s xs t, extras.Holds
    ((readArgs size extras (h.read.assign size extras) (h.exactRead size extras) p).context ctx.store).store
    n s xs t → extras.Holds ctx.store n s xs t

variable [Supports (frameHistory (bytes p)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : h.Limits size extras)

def assign (h : field.ReadCall ctx raw y left input ref fn current) (bindings : I → IntegerBindings)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : h.Limits size extras) :=
  Prepared.assignReadIn size extras (h.read.assign size extras) (h.exactRead size extras)
    bindings ref fn h.bodyReady h.resources.second h.accounted (tempId (scope.length+1)) tick limits

theorem bounds (bindings : I → IntegerBindings) :
    (h.assign size extras bindings tick limits).bounds =
      Resource.costs ⟨fun _ => 7⟩ ⟨fun _ => bytes p⟩ CResource.zero := by
  change sequenceCost standard oneStepCosts oneStepCosts
    (invocationCost standard oneStepCosts (costsFor (parameterBytes [p]))) = _
  rw [IntegerCall.invokeBounds]
  erw [IntegerCall.released 1 4 0 (bytes p)]
  simp only [Nat.zero_max]

variable {origin : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {firstCode : Certified ctx extras source origin size pre post left} {blocks : I → block}

def sequence (h : field.ReadCall ctx raw y left input ref fn current)
    (updates : field.Updates raw y bindings blocks firstCode)
    (visible : ∀ i xi g e le m, pre i xi g e le m →
      Resolves g e (tempId (scope.length+1)) (.Internal (IntegerCall.fn fn)) [intType p] (intType q))
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : h.Limits size extras) (keeps : Certified.KeepsLimits extras ctx.store) :=
  Certified.sequence h.resources (h.carrier.start firstCode blocks)
    (h.assign size extras bindings tick limits) (updates.coveredAt h.carrier)
    (by
      intro i xi ge e le m ready tr mid changed out
      have updated := updates.advance i xi ge e le m ready.1 tr mid changed out
      obtain ⟨off,bf,init,_⟩ := h.carrier.writable ready.2 updated
      exact ⟨visible i xi ge e le m ready.1,⟨_,off,bf,init⟩,updated.2.1⟩)
    tick keeps

/-- The argument reads its declared carrier after the first store.
The caller keeps both observations across frame allocation and release. -/
def deliver (h : field.ReadCall ctx raw y left input ref fn current)
    (updates : field.Updates raw y bindings blocks firstCode)
    (visible : ∀ i xi g e le m, pre i xi g e le m →
      Resolves g e (tempId (scope.length+1)) (.Internal (IntegerCall.fn fn)) [intType p] (intType q))
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (limits : h.Limits size extras) (keeps : Certified.KeepsLimits extras ctx.store)
    {priorSteps peak : Nat}
    (cost : firstCode.bounds = Resource.costs ⟨fun _ => priorSteps⟩ ⟨fun _ => peak⟩ CResource.zero) :
    let program := h.sequence size extras updates visible tick limits keeps
    { code : statement //
      (h.carrier.start firstCode blocks).Covered ∧ CExpr.SequenceProof ctx source left (invoke ref b fn) none ∧ code = program.val ∧
      ∀ i xi ge f c e le m, (h.carrier.start firstCode blocks).entry i xi ge e le m →
        let start := state.State f code c e le m
        Total xi ge start fun xs last =>
          (∃ prepared changed after out, last = .State f .Sskip c e out after ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk (.sliceRead dst w)) prepared (blocks i) (zOfInt field.point.1)
              (Aggregate.carrier (.sliceRead dst w) (field.updated raw y i)) = some changed ∧
            input.Writable (current i) ge e changed (blocks i) ∧
            input.observe (current i) = some (z i) ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block changed b) changed after ∧
            field.Writable (field.updated raw y i) ge e after (blocks i) ∧
            input.Writable (current i) ge e after (blocks i) ∧
            IntegerMatches ((bindings i).inScope scope) out ∧
            HoldsInt out (tempId scope.length) q (result i)) ∧
          events xs = CompCert4Lean.Common.Events.E0 ∧
          Budget start xs last (priorSteps + 9) (max peak (bytes p)) 0 ∧
          extras.Holds ctx.store (size i) start xs last } := by
  intro program
  refine ⟨program.val,updates.coveredAt h.carrier,h.resources,rfl,?_⟩
  intro i xi ge f c e le m entry start
  apply Total.weaken (program.property.2.2.2.2.2 i xi ge f c e le m entry)
  rintro xs last ⟨⟨out,after,done,t,u,mid,changed,tr,lhs,rfl,same,temps,_,held⟩,charged⟩
  have updated := updates.advance i xi ge e le m entry.1 t mid changed lhs
  have atRead := h.carrier.writable entry.2 updated
  obtain ⟨rfl,_,⟨prepared,prior,stored⟩,live⟩ := updated
  have budget :
      sequenceCost standard oneStepCosts (withExtras firstCode.bounds .nil)
        (withExtras (h.assign size extras bindings tick limits).bounds .nil) =
      Resource.costs ⟨fun _ => priorSteps + 9⟩ ⟨fun _ => max peak (bytes p)⟩ CResource.zero := by
    rw [cost,h.bounds size extras tick limits bindings]
    exact IntegerCall.released priorSteps 7 peak (bytes p)
  have actual := (congrArg (fun charges =>
    (required extras).Holds (withExtras charges ctx.store) (size i) start xs last) budget).mp charged
  obtain ⟨time,space,extra⟩ := actual
  exact ⟨⟨_,_,_,_,done,prior,stored,atRead,h.read.read i,same,
    live.unchanged same,atRead.unchanged same,temps,held⟩,tr,⟨time,space.space,space.exit⟩,extra⟩

end ReadCall

variable {steps : List Nat} {j : IntKind} {n : Nat}
    {sz' : CIntSize} {sg' : Bool} {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {input : FieldAccess base b steps u' tag v ds (.sliceRead j n)}
    {p q : IntKind} {z result : I → Int} {ref : Callee scope p q} {fn : Body p q z result}
    {first : field.PreparedCallUpdate ctx raw tree bindings x callee body}
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports storeHistory extras ctx.store]
    [Supports (frameHistory (bytes p)) extras ctx.store]

namespace PreparedCallUpdate.ThenReadCall
variable [Supports (frameHistory (bytes k)) extras ctx.store]

def blocks (h : first.ThenReadCall input ref fn current) (_ : I) :=
  (h.linked.initial field.layouts).nextblock

def deliver (h : first.ThenReadCall input ref fn current)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (one : (first.call.operand size extras (Together.firstId scope callee.toNat ref.toNat) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (two : h.use.Limits size extras := by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  h.use.deliver size extras (first.linkedUpdates size extras h.linked tick one)
    (fun _ _ _ _ _ _ ready => ready.2.2) tick two keeps
    (priorSteps := maxTests tree + 10) (peak := bytes k) (first.bounds size extras _ h.blocks tick one)

end PreparedCallUpdate.ThenReadCall

section
variable {d : IntegerDecl} {rhs : CheckedInteger (ScopedDraft scope) bindings d y}
    (plain : field.PreparedUpdate ctx raw rhs)

def PreparedUpdate.beforeCall (plain : field.PreparedUpdate ctx raw rhs) (fn : Body p q z result) :=
  (plain.assign size extras (fun _ =>
    (IntegerCall.initial fn (tempId (scope.length+1)) field.layouts).nextblock)).withLinks
    (fun ge e => Resolves ge e (tempId (scope.length+1)) (.Internal (IntegerCall.fn fn)) [intType p] (intType q))

omit [SupportsPure extras ctx.store] [Supports (frameHistory (bytes p)) extras ctx.store] in
theorem PreparedUpdate.linkedUpdates (fn : Body p q z result) :
    let initial := IntegerCall.initial fn (tempId (scope.length+1)) field.layouts
    field.Updates raw y bindings (fun _ => initial.nextblock) (plain.beforeCall size extras fn) := by
  intro initial
  have orig := plain.updates size extras initial
  refine ⟨?_,plain.initialized,fun _ _ _ _ _ _ entry => entry.1.2,?_⟩
  · intro _ _ _ _ _ _ _ _ carrier
    refine ⟨plain.domain,fun i => ?_⟩
    obtain ⟨e,m,alloc,link⟩ := field.callFrame fn
    obtain ⟨after,ready,prior⟩ := carrier.initialize i rfl alloc (plain.initialized i)
    exact ⟨Main.noProviders,_,e,_,after,⟨⟨(bindings i).initialized scope,ready⟩,link⟩,prior⟩
  · intro i xi ge e le m start
    exact orig.advance i xi ge e le m start.1

def ReadCall.afterUpdate (h : field.ReadCall ctx raw y (storeRhs rhs.term.expr) input ref fn current)
    (plain : field.PreparedUpdate ctx raw rhs)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : h.Limits size extras := by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  h.deliver size extras (plain.linkedUpdates size extras fn)
    (fun _ _ _ _ _ _ ready => ready.2) tick limits keeps (priorSteps := 1) (peak := 0) rfl

end

end LeanC.Native.Aggregate.FieldAccess

namespace LeanC.Native.Aggregate.Packed.Writer.Prepared
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {S : Type} [IsCType S] {src k : IntKind} {w : Nat}
    {source : CExpr (ScopedDraft (slots S src)) (IntTy (bitResultKind k w))}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {writer : Writer S src k w source path u' tag v ds}
    {fn : FunctionRef scope S src k w} {obj : CVarRef (ScopedDraft scope) S}
    {arg : CVarRef (ScopedDraft scope) (IntTy src)} {raw x : I → Int}
variable (h : Prepared ctx writer fn obj arg raw x)

def place (_h : Prepared ctx writer fn obj arg raw x) :=
  writer.rooted.compile writer.original _ writer.agrees

private def pointerTy (first : Selection) := type.Tpointer (annotation first) noattr

private def formalsFor (first : Selection) (src : IntKind) : List (ident × Ctypes.type) :=
  [(tempId 0,pointerTy first),(tempId 1,intType src)]

def definition (_h : Prepared ctx writer fn obj arg raw x) :=
  storeAndReturn (formalsFor (root u' tag v ds) src) (intType (bitResultKind k w))
    _h.place.val.2 (localPlace (tempId 1) (intType src))

def frameSize (src : IntKind) := 8 + IntegerCall.bytes src

private theorem amount (g : genv) (first : Selection) (src : IntKind) :
    frameBytes g (formalsFor first src) = frameSize src := by
  simp only [formalsFor,frameBytes,List.map_cons,List.sum_cons,List.map_nil,List.sum_nil,Nat.add_zero]
  have eq := (Heap.layout_exact g.genv_cenv (fixedDecl src)).1
  change intOfZ (sizeof g.genv_cenv (intType src)) = _ at eq
  rw [eq]
  rfl

/-- The byte and bit positions follow from the callee's expression.
Only the root address is supplied by the caller. -/
theorem location {g : genv} (built : Built (declarations u' tag ds) g.genv_cenv) :
    let first := root u' tag v ds
    let start := indirectPlace (localPlace (tempId 0) (pointerTy first)) (annotation first)
    ∃ bf, Slice h.place.val.1.2.2.spec bf ∧ SliceFits bf ∧
      readable h.place.val.1 = some (.sliceRead k w) ∧ writer.point.2 = positionOf bf ∧
      Ptrofs.unsigned (Ptrofs.repr (zOfInt writer.point.1)) = zOfInt writer.point.1 ∧
      ∀ {e le m b}, ExactLocation g e le m start b Ptrofs.zero .Full →
        ExactLocation g e le m h.place.val.2 b (Ptrofs.repr (zOfInt writer.point.1)) bf := by
  intro first start
  have present : ∀ r ∈ first.2.2.collect row, r ∈ declarations u' tag ds :=
    fun _ h => List.mem_eraseDups.mpr h
  have lowered : lowerPath first source = some (h.place.val.1,h.place.val.2) := h.place.property.1
  obtain ⟨_,off,bf,slice,fits,inside,coord,loc⟩ := writer.rooted.location writer.original
    (start := start) rfl built present rfl writer.agrees lowered
  obtain ⟨_,_,_,_,same,xy⟩ := FieldLayout.locate_from writer.rooted writer.original
    built present rfl writer.agrees lowered
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (same.symm.trans coord))
  have point := writer.point_eq
  rw [FieldLayout.table_eq (declarations_ordered _ _ _) built] at point
  have eq := Prod.mk.inj (Option.some.inj (point.symm.trans xy))
  have read := writer.kind
  rw [readKind,h.place.property.2.1] at read
  have small := writer.fits
  rw [FieldLayout.root_eq built v] at small
  erw [eq.1]
  exact ⟨_,slice,fits,read,eq.2,inside.unsigned small,loc⟩

/-- Caller-side evidence uses the existing local-field invariant. The
local view never contributes an instruction to the callee. -/
def Ready (_h : Prepared ctx writer fn obj arg raw x) (i : I) (g : genv) (e : env) (m : mem)
    (b : block) :=
  ∃ view : CExpr (ScopedDraft scope) (IntTy (bitResultKind k w)),
    ∃ field : FieldAccess obj view path u' tag v ds (.sliceRead k w),
      field.point = writer.point ∧ field.Writable (raw i) g e m b

def Effect (_h : Prepared ctx writer fn obj arg raw x) (i : I) (b : block) (m final : mem) : Prop :=
  let chunk := readChunk (.sliceRead k w)
  let off := zOfInt writer.point.1
  let word := carrier (.sliceRead k w) (replace writer.point.2 w (raw i) (x i))
  (∃ entered changed, Mem.unchanged_on (fun p _ => Mem.valid_block m p) m entered ∧
    Mem.store chunk entered b off word = some changed ∧
    Mem.unchanged_on (fun p _ => Mem.valid_block m p) changed final) ∧
    Mem.load chunk final b off = some word ∧ Mem.valid_access final chunk b off .Writable

private theorem identityCast {k : IntKind} {z : Int} (ok : InRange k z) (m : mem) :
    Cop.sem_cast (intValue k z) (intType k) (intType k) m = some (intValue k z) := by
  rw [int_cast _ _ ok,convert_preserves ok]

variable (extras : Rules ctx.rs) [Supports (storeFrameHistory (frameSize src)) extras ctx.store]

/-- The pointer parameter is reloaded after the store. Both frame
transitions preserve the caller's live block, including write access. -/
theorem calleeReturns {g e m b} {i : I} (ready : h.Ready i g e m b)
    (size : Nat) (xi : ExternalCalls) :
    Returns (required extras) (withExtras (storeFrameCosts (frameSize src)) ctx.store) size xi g
      (.Internal h.definition) [.Vptr b Ptrofs.zero,intValue src (x i)] m
      (fun tr out final => tr = E0 ∧ out = intValue (bitResultKind k w) (windowValue k.signed w (x i)) ∧
        InRange (bitResultKind k w) (windowValue k.signed w (x i)) ∧ h.Effect i b m final) := by
  let first := root u' tag v ds
  let ptr := Binding.address (tempId 0) (annotation first) b Ptrofs.zero
  let input := Binding.mk (tempId 1) (fixedDecl src) (x i) (h.range i)
  let ps := [ptr,input]
  have distinct : (ps.map Binding.id).Nodup := by
    change [tempId 0,tempId 1].Nodup
    decide
  obtain ⟨localEnv,allocated,entered,_,frame⟩ := frame_exists g m distinct
  have entry := frame.entry_preserves
  obtain ⟨view,field,same,writable⟩ := ready
  obtain ⟨off,_,init,access⟩ := FieldAccess.Writable.unchanged writable entry
  obtain ⟨ce,_,_,coord,loaded⟩ := init
  have atByte := congrArg Prod.fst (Option.some.inj ((field.located coord).symm.trans field.point_eq))
  rw [show off = field.point.1 from atByte,same] at access loaded
  have built : Built (declarations u' tag ds) g.genv_cenv := ce.symm ▸ field.lower.property.registration
  obtain ⟨bf,slice,fits,readable,position,repr,loc⟩ := h.location built
  have ptrIn : ptr ∈ ps := .head _
  have inputIn : input ∈ ps := .tail _ (.head _)
  let le := create_undef_temps []
  have dest := loc (Static.deref_exact (annotation first) (frame.bound.read ptrIn le))
  let rhs := localPlace (tempId 1) (intType src)
  obtain ⟨changed,written,step⟩ := update_at (rhs := rhs) slice fits dest h.place.property.2.2.2
    readable (h.initialized i) (by rw [Mem.loadv,repr]; exact loaded) (by rw [repr]; exact access)
    rfl (h.range i) (frame.bound.read inputIn le)
  have ok := writer.admits (h.initialized i)
  rw [position] at ok
  have stored := written.exactStore ok (by rw [repr]; exact loaded)
  rw [repr,← position] at stored
  have valid := FieldAccess.Writable.valid writable
  have reload := written.read (loc (Static.deref_exact (annotation first)
    (frame.read_after_store valid stored ptrIn le)))
  refine frame.storeReturns (ctx := ctx) (extras := extras) (action := .Sassign h.place.val.2 rhs)
    (ty := intType (bitResultKind k w)) (body := h.place.val.2)
    (out := intValue (bitResultKind k w) (windowValue k.signed w (x i)))
    (amount g first src) stored reload ?_ ?_ size xi (step xi)
  · have ty : typeof h.place.val.2 = intType (bitResultKind k w) := by
      rw [h.place.property.2.2.2,(read_layout readable slice).1,resultOfRead]
      cases bitResultKind k w <;> rfl
    rw [ty]
    exact identityCast written.1 changed
  · intro final saved
    have perm := Mem.store_valid_access_1 _ _ _ _ _ _ stored _ _ _ _ access
    refine ⟨rfl,rfl,written.1,⟨_,_,entry,stored,saved⟩,Mem.load_unchanged_on _ _ _ _ _ _ _ saved
      (fun _ _ => valid) ?_,?_,perm.2⟩
    · exact (Mem.load_store_same _ _ _ _ _ _ stored).trans (congrArg some
        (carrier_roundtrip (read_layout readable slice).2 (Packed.range (writer.admits (h.initialized i)) _)))
    · intro byte within
      have p := perm.1 byte within
      exact (saved.unchanged_on_perm _ _ _ _ valid (Mem.perm_valid_block _ _ _ _ _ p)).mp p


def symbol (_h : Prepared ctx writer fn obj arg raw x) : ident := tempId (scope.length+1)

def layouts (_h : Prepared ctx writer fn obj arg raw x) :=
  DeclaredPath.layoutProgram u' tag ds writer.unique

def image := functionImage h.definition h.symbol h.layouts

def initial :=
  (Genv.init_mem (Static.image h.image)).get
    (Option.isSome_iff_exists.mpr (function_initialized h.definition h.symbol h.layouts))

def code :=
  let first := root u' tag v ds
  callCode (some (tempId scope.length)) h.symbol [pointerTy first,intType src] (intType (bitResultKind k w))
    [addressOf (localPlace (tempId obj.toNat) (annotation first)),.Etempvar (tempId arg.toNat) (intType src)]

omit [Supports (storeFrameHistory (frameSize src)) extras ctx.store] in
theorem single_call : CExpr.ComputesScalar.directCalls h.code = some [h.symbol] ∧
    CExpr.ComputesScalar.directCalls h.definition.fn_body = some [] := ⟨rfl,rfl⟩

def entry (b : block) : Entry I := fun i _ ge e le m =>
  Resolves ge e h.symbol (.Internal h.definition)
    [pointerTy (root u' tag v ds),intType src] (intType (bitResultKind k w)) ∧
  h.Ready i ge e m b ∧ PTree.get (tempId arg.toNat) le = some (intValue src (x i))

def result (b : block) (i : I) (le : temp_env) (m : mem) : Post := fun tr last after =>
  let z := windowValue k.signed w (x i)
  tr = E0 ∧ last = PTree.set (tempId scope.length) (intValue (bitResultKind k w) z) le ∧
    (PTree.get (tempId scope.length) last).bind (observeInt (bitResultKind k w)) = some z ∧
    h.Effect i b m after ∧ ∀ j, j < scope.length → PTree.get (tempId j) last = PTree.get (tempId j) le

abbrev Limits (ctx : ScopedDraft scope) (extras : Rules ctx.rs) := KeepsCall ctx extras

variable (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok)

def assign (b : block) (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
      by exact standard_tick) (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :
    Certified ctx extras (writer.invoke fn obj arg)
      (fun term stmt => term = writer.invoke fn obj arg ∧ MapsSlot (symbols fn.toNat h.symbol) fn.toNat h.symbol ∧
        ctx.coversCall scope (writer.site fn) writer.charges ∧
        type_of_fundef (.Internal h.definition) = .Tfunction
          [pointerTy (root u' tag v ds),intType src] (intType (bitResultKind k w))
          CompCert4Lean.Common.AST.cc_default ∧ stmt = h.code)
      size (h.entry b) (h.result b) := by
  let bound := invocationCost standard oneStepCosts (storeFrameCosts (frameSize src))
  refine ⟨h.resources,h.code,bound,⟨rfl,named _ _,h.accounted,rfl,rfl⟩,?_⟩
  rintro i xi g f c e le m ⟨linked,ready,input⟩
  have witness := ready
  obtain ⟨_,_,_,_,_,init,_⟩ := witness
  have run : Executes (required extras) (withExtras bound (invocationCost extras ctx.store ctx.store))
      (size i) xi g f c e le m h.code (h.result b i le m) := by
    unfold bound
    rw [invocation_split]
    apply Executes.call (tick _) linked
      (.cons (exact_local g e le m init.2.2.1).address rfl
        (.cons (temp_exact _ input) (identityCast (h.range i) m) .nil))
      (h.calleeReturns extras ready _ xi)
    rintro _ _ _ ⟨rfl,rfl,range,effect⟩
    refine ⟨rfl,rfl,?_,effect,?_⟩
    · simp only [set_opttemp]
      erw [PTree.gss,Option.bind_some]
      exact observe_int range
    · intro j lt
      exact PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))
  apply Total.weaken run
  rintro xs t ⟨done,steps,space,more⟩
  exact ⟨done,steps,space,keeps _ _ _ _ more⟩

variable {view : CExpr (ScopedDraft scope) (IntTy (bitResultKind k w))}
    {field : FieldAccess obj view path u' tag v ds (.sliceRead k w)}
    {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess obj next steps u' tag v ds (.sliceRead j n)}
    {current observed : I → Int}

omit [Supports (storeFrameHistory (frameSize src)) extras ctx.store] in
/-- Link the actual writer and construct all required initial bytes
in one caller allocation. Only bytes outside the written unit need
additional initialization for a later access. -/
theorem realize (pos : field.point = writer.point)
    (use : field.CarrierAfter other (field.updated raw x) current) (i : I) (xi : ExternalCalls) :
    ∃ e le m, h.entry h.initial.nextblock i xi (globalenv h.image) e le m ∧
      field.Prior other (current i) (globalenv h.image) e m h.initial.nextblock := by
  let g := globalenv h.image
  let vars := [(tempId obj.toNat,annotation (root u' tag v ds))]
  obtain ⟨e,m,alloc⟩ := allocate_frame g empty_env h.initial vars
  have visible := DeclaredPath.visible (base := obj) alloc (i := scope.length+1) (Nat.le_succ _)
  obtain ⟨after,ready,prior⟩ := use.initialize i rfl alloc (h.initialized i)
  let le := PTree.set (tempId arg.toNat) (intValue src (x i)) (PTree.empty _)
  exact ⟨e,le,after,⟨function_resolves (fn := h.definition) rfl h.layouts visible,
    ⟨view,field,pos,ready⟩,PTree.gss _ _ _⟩,prior⟩

theorem covered : (h.assign extras size h.initial.nextblock tick keeps).Covered := by
  refine ⟨h.domain,fun i => ?_⟩
  obtain ⟨view,field,pos⟩ := writer.view obj
  obtain ⟨e,le,m,ready,_⟩ := h.realize pos (.same (field.sameCarrier field rfl rfl)) i Main.noProviders
  exact ⟨_,_,e,le,m,ready⟩

def deliver (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
      by exact standard_tick) (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok) :=
  (h.covered extras size tick keeps).deliver

/-- Every execution of the delivered call returns the source result.
The complete updated carrier remains readable and writable. -/
theorem implements {i xi g f c e le m}
    (start : h.entry h.initial.nextblock i xi g e le m) :
    let stmt := (h.deliver extras size tick keeps).val
    let s := state.State f stmt c e le m
    Total xi g s fun xs last =>
      (∃ out final, last = .State f .Sskip c e out final ∧ h.result h.initial.nextblock i le m (events xs) out final) ∧
      Budget s xs last 7 (frameSize src) 0 ∧ extras.Holds ctx.store (size i) s xs last := by
  let op := h.assign extras size h.initial.nextblock tick keeps
  have eq : op.bounds = Resource.costs ⟨fun _ => 7⟩ ⟨fun _ => frameSize src⟩ CResource.zero :=
    invocationReleased 5 (frameSize src)
  apply Total.weaken (op.guarantees i xi g f c e le m start)
  rintro xs last ⟨post,budget,extra⟩
  unfold Certified.steps Certified.space at budget
  rw [eq] at budget
  exact ⟨post,budget,extra⟩


namespace ThenRead
open LeanC.CExpr.ComputesScalar

variable {h : Prepared ctx writer fn obj arg raw x} (use : h.ThenRead field other current observed)

def entry (_use : h.ThenRead field other current observed) (b : block) : Entry I :=
  fun i xi g e le m => h.entry b i xi g e le m ∧ field.Prior other (current i) g e m b

omit [Supports (storeFrameHistory (frameSize src)) extras ctx.store] in
theorem fromImage (i : I) (xi : ExternalCalls) :
    ∃ e le m, use.entry h.initial.nextblock i xi (globalenv h.image) e le m :=
  h.realize use.position use.carrier i xi

omit [Supports (storeFrameHistory (frameSize src)) extras ctx.store] in
theorem writable {i xi g e le m b} (start : use.entry b i xi g e le m) :
    field.Writable (raw i) g e m b := by
  obtain ⟨_,access,pos,ready⟩ := start.1.2.1
  exact (access.sameCarrier field (congrArg Prod.fst (pos.trans use.position.symm)) rfl).writable ready

omit [Supports (storeFrameHistory (frameSize src)) extras ctx.store] in
/-- A concrete pre-state fixes both observations, including the bytes
used to complete a wider read. -/
theorem unique {raw' x' current' observed' : I → Int}
    {prev : Prepared ctx writer fn obj arg raw' x'}
    (second : prev.ThenRead field other current' observed')
    {i xi g e le m b} (one : use.entry b i xi g e le m) (two : second.entry b i xi g e le m) :
    raw i = raw' i ∧ x i = x' i ∧ current i = current' i ∧ observed i = observed' i := by
  have prior := FieldAccess.Writable.unique (use.writable one) (second.writable two)
  have first := congrArg (Option.bind · (observeInt src)) one.1.2.2
  have next := congrArg (Option.bind · (observeInt src)) two.1.2.2
  rw [Option.bind_some,observe_int (h.range i)] at first
  rw [Option.bind_some,observe_int (prev.range i)] at next
  have input := Option.some.inj (first.symm.trans next)
  have eq := use.carrier.unique second.carrier
    (by unfold FieldAccess.updated; rw [prior,input]) one.2 two.2
  have read := use.read.read i
  rw [eq] at read
  exact ⟨prior,input,eq,Option.some.inj (read.symm.trans (second.read.read i))⟩

omit [Supports (storeFrameHistory (frameSize src)) extras ctx.store] in
theorem advance {i xi g e le m b final} (start : use.entry b i xi g e le m)
    (effect : h.Effect i b m final) :
    field.Writable (field.updated raw x i) g e final b ∧ other.Writable (current i) g e final b := by
  obtain ⟨⟨entered,changed,prior,put,release⟩,_⟩ := effect
  apply use.carrier.afterCall (use.writable start) start.2 prior _ release
  unfold FieldAccess.updated
  rw [use.position]
  exact put

def first (_use : h.ThenRead field other current observed) := (h.assign extras size h.initial.nextblock tick keeps).withEntry
  (fun i _ ge e _ m => field.Prior other (current i) ge e m h.initial.nextblock)

theorem covered : (use.first extras size tick keeps).Covered := by
  refine ⟨h.domain,fun i => ?_⟩
  obtain ⟨e,le,m,ready⟩ := use.fromImage i Main.noProviders
  exact ⟨_,_,e,le,m,ready⟩

variable [SupportsPure extras ctx.store]
    (seq : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok)

/-- Keep the call result at the first fresh slot. The next identifier
belongs to the linked writer, so place the read after both. -/
def deliver (use : h.ThenRead field other current observed)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Limits ctx extras := by intro _ _ _ _ ok; exact ok)
    (seq : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence use.both (use.first extras size tick keeps)
    (use.read.assignAt (scope.length+2) size extras) (use.covered extras size tick keeps)
    (by
      intro i xi ge e le m ready tr mid final post
      obtain ⟨off,bf,init,_⟩ := (use.advance ready post.2.2.2.1).2
      exact ⟨_,off,bf,init⟩)
    tick seq

theorem calls :
    directCalls (use.deliver extras size tick keeps seq).val = some [h.symbol] ∧
    directCalls h.definition.fn_body = some [] := ⟨rfl,rfl⟩

/-- Both observations belong to the same call and read. The original
call effect records frame entry, the caller-visible store and frame release. -/
theorem implements {i xi g f c e le m}
    (ready : use.entry h.initial.nextblock i xi g e le m) :
    let b := h.initial.nextblock
    let s := state.State f (use.deliver extras size tick keeps seq).val c e le m
    Total xi g s fun xs last =>
      (∃ out final, last = .State f .Sskip c e out final ∧
        h.Effect i b m final ∧ field.Writable (field.updated raw x i) g e final b ∧
        other.Writable (current i) g e final b ∧ other.observe (current i) = some (observed i) ∧
        (PTree.get (tempId scope.length) out).bind (observeInt (bitResultKind k w)) =
          some (windowValue k.signed w (x i)) ∧
        (PTree.get (tempId (scope.length+2)) out).bind (observeInt (bitResultKind j n)) =
          some (observed i) ∧
        ∀ r, r < scope.length → PTree.get (tempId r) out = PTree.get (tempId r) le) ∧
      events xs = E0 ∧ Budget s xs last 10 (frameSize src) 0 ∧ extras.Holds ctx.store (size i) s xs last := by
  intro b s
  let program := use.deliver extras size tick keeps seq
  apply Total.weaken (program.property.2.2.2.2.2 i xi g f c e le m ready)
  rintro xs last ⟨⟨out,final,done,_,_,mid,changed,trace,call,quiet,same,read,_,assigned,back⟩,charged⟩
  obtain ⟨silent,_,held,effect,preserved⟩ := call
  subst final
  rw [silent,quiet] at trace
  obtain ⟨live,after⟩ := use.advance ready effect
  have saved (r : Nat) (lt : r < scope.length + 2) : PTree.get (tempId r) out = PTree.get (tempId r) mid := by
    rw [assigned]
    exact PTree.gso _ _ (fun eq => Nat.ne_of_lt lt (tempId_injective eq))
  have budget :
      sequenceCost standard oneStepCosts (withExtras (use.first extras size tick keeps).bounds .nil)
        (withExtras (use.read.assignAt (scope.length+2) size extras).bounds .nil) =
      Resource.costs ⟨fun _ => 10⟩ ⟨fun _ => frameSize src⟩ CResource.zero := by
    change sequenceCost standard oneStepCosts
      (invocationCost standard oneStepCosts (storeFrameCosts (frameSize src))) oneStepCosts = _
    erw [invocationReleased 5 (frameSize src)]
    erw [IntegerCall.released 7 1 (frameSize src) 0]
    rw [Nat.max_zero]
  have actual := (congrArg (fun charges =>
    (required extras).Holds (withExtras charges ctx.store) (size i) s xs last) budget).mp charged
  obtain ⟨time,space,extra⟩ := actual
  refine ⟨⟨_,_,done,effect,live,after,read,?_,?_,fun r lt =>
    (saved r (by omega)).trans (preserved r lt)⟩,trace,⟨time,space.space,space.exit⟩,extra⟩
  · rw [saved _ (by omega)]
    exact held
  · exact back

end ThenRead

end LeanC.Native.Aggregate.Packed.Writer.Prepared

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

import LeanC.Native.ForwardBinding
import LeanC.Native.StaticPool
import LeanC.Native.Traversal
import LeanC.Native.GuardedRead
import LeanC.Contract.SearchObservation

/-! A linked search call saves its result for a checked continuation.
Its arguments can come from the caller's frame or an existing statement.
Both proofs consume the same return value and post-call memory. -/
namespace LeanC.LibcBuffer

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate

variable {h : CHeap scalarTarget} {count : Int} {n start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte, count⟩) (xs : Fin n → Int)
variable (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))

open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events

variable {ids : Blocks} {m : mem}
theorem address_null (b : block) (result : Option (Fin n)) :
    address b start result = Vnullptr ↔ result = none := by
  cases result
  · exact iff_of_true rfl rfl
  · constructor <;> intro e <;> cases e

include fits range in
/-- Transfer both matches and earlier mismatches. Comparing the target
datum requires that the needle has already been converted to a byte. -/
theorem load_eq_iff (world : Realizes h ids m)
    (agree : Agrees h (contents ref xs start) ids m) (i : Fin n)
    {z : Int} (needle : InRange .u8 z) :
    Mem.loadv .Mint8unsigned m (address (ids ref.id) start (some i)) =
      some (scalarDatum byte.kind z) ↔ xs i = z := by
  rw [load ref xs fits world agree i, Option.some.injEq]
  constructor
  · intro eq
    have decoded := congrArg (readBack byte.kind) eq
    rw [read_back (k := byte.kind) (range i), read_back (k := byte.kind) needle] at decoded
    exact Option.some.inj decoded
  · exact congrArg _

end LeanC.LibcBuffer

namespace LeanC.Native.SearchBinding.Callee
open LeanC LeanC.BoundedScan LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.LibcScan LeanC.LibcFunction
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def calleeCost := costs ⟨fun n => 6*n+7⟩ ⟨fun _ => 20⟩ CResource.zero

variable {ctx : Nat → ScopedDraft LibcMemchr.slots}
    {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem}

def result (ids : Blocks) (start : Nat) (c : Int) (m : mem) : ReturnPost := fun tr v after =>
  tr = E0 ∧ v = LibcBuffer.address (ids ref.id) start (memchr xs c) ∧
  Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
  (v = Vnullptr ↔ memchr xs c = none) ∧
  (v ≠ Vnullptr → Mem.loadv .Mint8unsigned after v =
    some (scalarDatum LibcBuffer.byte.kind (convertInt .u8 c)))

theorem returnsAt (paid : Ready ctx) (ge : genv)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    (xi : ExternalCalls) :
    Returns standard calleeCost n xi ge (.Internal (definition paid))
      (arguments (ids ref.id) start n c) m (result ref xs ids start c m) := by
  intro k resume
  apply Total.weaken (executes ref xs paid fits range arg world agree ge xi k resume)
  rintro log last ⟨after,eq,silent,_,cost,same⟩
  refine ⟨⟨_,after,eq,silent,rfl,same,LibcBuffer.address_null _ _,?_⟩,standard_iff.mpr
    (cost.relax (Nat.add_le_add_right (Scan.steps_le _) 2) (Nat.le_refl _) (Nat.le_refl _))⟩
  change LibcBuffer.address (ids ref.id) start (memchr xs c) ≠ Vnullptr →
    Mem.loadv .Mint8unsigned after (LibcBuffer.address (ids ref.id) start (memchr xs c)) = _
  have first := located xs c
  cases e : memchr xs c with
  | none => exact fun ne => (ne rfl).elim
  | some i =>
    rw [e] at first
    intro _
    exact (LibcBuffer.load_eq_iff ref xs fits range (world.unchanged same)
      (agree.unchanged same) i (convert_range .u8 c)).mpr first.1

end LeanC.Native.SearchBinding.Callee

namespace LeanC.Native.SearchBinding
open LeanC LeanC.Contracts LeanC.LibcScan
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {ids : Blocks} {m : mem} {e : env} {le : temp_env}
    {w : Contents}

/-- A search reads just one slice of the agreed contents. -/
theorem slice_agrees (a : LibcDifference.Slice w ref start xs)
    (agree : Agrees h w ids m) : Agrees h (LibcBuffer.contents ref xs start) ids m := by
  intro d size r i z known
  apply agree r i
  unfold LibcBuffer.contents at known
  split at known
  · rename_i inside
    have atIndex := a.2 ⟨i.val - start,inside.2.2⟩
    rw [inside.1]
    simp only [Nat.add_sub_of_le inside.2.1] at atIndex
    exact atIndex.trans known
  · contradiction

def withArguments (slot : Nat) (args : List expr) (p : ident) (next : statement) :=
  savedCall (Static.poolId 0 slot) p (LibcFunction.params.map Prod.snd) voidPtr args next

open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Integers

/-- The continuation receives the post-call register and memory. The
non-null case supplies both weak validity and the initialized byte. -/
def Consumer (p dst : ident) (null : Bool) (x answer : Int)
    (next : statement) (bound : RStore [StepCost,Storage]) : Prop :=
  ∀ {ge : genv} {e : env} {le : temp_env} {m : mem} {v : val} {size : Nat}
    {xi : ExternalCalls} {fn : function} {k : cont} {post : Post},
    PTree.get p le = some v →
    (null = true → v = Vnullptr) →
    (null = false → ∃ b i, v = ptrValue Copy.byte b i ∧
      Mem.weak_valid_pointer m b (Ptrofs.unsigned (sizeWord (offset Copy.byte i))) = true ∧
      Mem.loadv .Mint8unsigned m v = some (scalarDatum Copy.byte.kind x) ∧ InRange .u8 x) →
    post E0 (PTree.set dst (intValue .s32 answer) le) m →
    Executes standard bound size xi ge fn k e le m next post

theorem nullConsumer (p dst : ident) (null : Bool) (x : Int) :
    Consumer p dst null x (truthInt null) (.Sset dst (Native.GuardedRead.test p)) pureCosts := by
  intro ge e le m v size xi fn k post held miss hit finish
  refine Executes.set (Native.GuardedRead.test_exact held miss ?_) (standard_tick size _ _ rfl) finish
  intro h
  obtain ⟨b,i,eq,weak,_⟩ := hit h
  exact ⟨b,i,eq,weak⟩

theorem readConsumer (p dst : ident) (xs : Bytes n) (needle : Int) :
    Consumer p dst (memchr xs needle).isNone (convertInt .u8 needle)
      (Contracts.GuardedRead.value xs needle) (Native.GuardedRead.code p dst)
      Native.GuardedRead.cost := by
  intro ge e le m v size xi fn k post held miss hit finish
  refine Native.GuardedRead.executes held miss hit ?_
  rw [show (if (memchr xs needle).isNone then 0 else convertInt .u8 needle) =
    Contracts.GuardedRead.value xs needle by
      unfold Contracts.GuardedRead.value; cases memchr xs needle <;> rfl]
  exact finish

/-- Recover both the weak validity needed by the null test and the
matching byte needed by a load from the memory the call actually returned. -/
theorem consumeValue {needle : Int} (a : LibcDifference.Slice w ref start xs)
    (world : Realizes h ids m) {xi : ExternalCalls} {ge : genv} {caller : function}
    {k : cont} {p dst : ident} {answer : Int} {next : statement}
    {bound : RStore [StepCost,Storage]} {tr v after} {post : Post}
    (consume : Consumer p dst (memchr xs needle).isNone (convertInt .u8 needle) answer next bound)
    (result : Callee.result ref xs ids start needle m tr v after)
    (held : PTree.get p le = some v)
    (finish : post E0 (PTree.set dst (intValue .s32 answer) le) after) :
    Executes standard bound n xi ge caller k e le after next post := by
  refine consume held ?_ ?_ finish
  · exact fun miss => result.2.2.2.1.mpr (Option.isNone_iff_eq_none.mp miss)
  · intro hit
    have found : memchr xs needle ≠ none := fun eq => by rw [eq] at hit; contradiction
    obtain ⟨i,eq⟩ := Option.ne_none_iff_exists'.mp found
    have live := world.unchanged result.2.2.1
    have index := a.1
    refine ⟨ids ref.id,start+i.val,?_,live.weak_valid ref (by omega),?_,convert_range .u8 _⟩
    · rw [result.2.1,eq]
      rfl
    · exact result.2.2.2.2 (fun null => found (result.2.2.2.1.mp null))

/-- Both formal reads and saved variable reads supply the same return
postcondition. The guarded consumer only uses the returned pointer and
the post-call memory, independently of how the arguments were obtained. -/
theorem consumeResult (slot : Nat) {needle : Int} (a : LibcDifference.Slice w ref start xs)
    (world : Realizes h ids m) {xi : ExternalCalls} {ge : genv} {caller : function}
    {k : cont} {p dst : ident} {args : List expr}
    {answer : Int} {next : statement} {bound : RStore [StepCost,Storage]}
    (consume : Consumer p dst (memchr xs needle).isNone (convertInt .u8 needle) answer next bound)
    (run : Resource.Executes standard (invocationCost standard pureCosts Callee.calleeCost)
      n xi ge caller (.Kseq next k) e le m
      (callCode (some p) (Static.poolId 0 slot) (LibcFunction.params.map Prod.snd) voidPtr args)
      (fun tr out after => ∃ v, out = PTree.set p v le ∧
        Callee.result ref xs ids start needle m tr v after)) :
    Resource.Executes standard (sequenceCost standard pureCosts
        (invocationCost standard pureCosts Callee.calleeCost) bound) n xi ge caller k e le m
      (withArguments slot args p next)
      (fun tr out after => tr = E0 ∧ ∃ v,
        out = PTree.set dst (intValue .s32 answer)
          (PTree.set p v le) ∧ Callee.result ref xs ids start needle m tr v after) := by
  apply Saved.bind p run
  intro tr v after result held
  apply consumeValue a world consume result held
  have silent := result.1
  subst tr
  exact ⟨rfl,v,rfl,result⟩

open CompCert4Lean.Foundation.Numbers.Rocq.Coq (posToNat posToNat_posOfNat)

/-- Put formals beyond the called symbol and both temporary identifiers.
The same choice is made for the declarations and initialized arguments. -/
def formalBase (slot : Nat) (saved dst : ident) :=
  max (slot + 2) (max (posToNat saved) (posToNat dst))

def formalId (base i : Nat) := tempId (base + i)

def parameters (slot : Nat) (saved dst : ident) :=
  LibcFunction.params.mapIdx (fun i d => (formalId (formalBase slot saved dst) i,d.2))

theorem formalNames (slot : Nat) (saved dst : ident) :
    let names := (parameters slot saved dst).map Prod.fst
    names.Nodup ∧ Static.poolId 0 slot ∉ names ∧ saved ∉ names ∧ dst ∉ names := by
  let base := formalBase slot saved dst
  let ids := [formalId base 0,formalId base 1,formalId base 2]
  have fresh (id : ident) (early : posToNat id ≤ base) : id ∉ ids := by
    have ne (i : Nat) (eq : id = formalId base i) : False := by
      have bad := congrArg posToNat eq
      unfold formalId tempId at bad
      rw [posToNat_posOfNat (by omega)] at bad
      omega
    intro h
    rcases List.mem_cons.mp h with h | h
    · exact ne 0 h
    rcases List.mem_cons.mp h with h | h
    · exact ne 1 h
    exact ne 2 (List.mem_singleton.mp h)
  refine ⟨?_,fresh _ ?_,fresh _ ?_,fresh _ ?_⟩
  · change ids.Nodup
    have neq : ∀ i j : Nat, i ≠ j → tempId i ≠ tempId j :=
      fun _ _ ne eq => ne (tempId_injective eq)
    simp [ids,formalId,neq]
  · unfold Static.poolId tempId
    rw [posToNat_posOfNat (by omega)]
    unfold base formalBase
    omega
  · unfold base formalBase
    omega
  · unfold base formalBase
    omega

def rename (base i : Nat) : Binding → Binding
  | .mk _ decl z valid => .mk (formalId base i) decl z valid
  | .address _ ty b ofs => .address (formalId base i) ty b ofs

def caller (slot : Nat) (saved dst : ident) (next : statement) :=
  let ps := parameters slot saved dst
  forwardFunction ps ps (Static.poolId 0 slot) saved voidPtr next
    (intType .s32) (.Etempvar dst (intType .s32))

variable {ctx : Nat → ScopedDraft LibcMemchr.slots}

def Linked (slot : Nat) (paid : LibcFunction.Ready ctx) (ge : genv) :=
  Resolves ge empty_env (Static.poolId 0 slot) (.Internal (LibcFunction.definition paid))
    (LibcFunction.params.map Prod.snd) voidPtr

def result (initial : mem) (answer : Int) : ReturnPost := fun tr v final =>
  tr = E0 ∧ v = intValue .s32 answer ∧
    Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial final

/-- The continuation uses the actual pointer from search. The only
memory needed at entry represents the source heap and its contents.
The caller's frame and the inner search frame cost 20 bytes each. -/
theorem execute {initial : mem} {ge : genv} {needle : Int}
    (slot : Nat) (saved dst : ident) (paid : LibcFunction.Ready ctx)
    (link : Linked slot paid ge) (valid : ValidContents h w)
    (a : LibcDifference.Slice w ref start xs) (arg : InRange .s32 needle)
    (world : Realizes h ids initial) (agree : Agrees h w ids initial) (xi : ExternalCalls)
    {answer : Int} {next : statement} {steps : Nat}
    (consumer : Consumer saved dst (memchr xs needle).isNone
      (convertInt .u8 needle) answer next
      (Resource.costs ⟨fun _ => steps⟩ CResource.zero CResource.zero)) :
    Returns standard (Resource.costs ⟨fun n => 6*n+15+steps⟩ ⟨fun _ => 40⟩ CResource.zero)
      n xi ge (.Internal (caller slot saved dst next)) (LibcFunction.arguments (ids ref.id) start n needle)
      initial (result initial answer) := by
  let ps := (LibcFunction.bindings (ids ref.id) start arg a.length).mapIdx
    (rename (formalBase slot saved dst))
  have unique : (ps.map Binding.id).Nodup := (formalNames slot saved dst).1
  have absent : Static.poolId 0 slot ∉ (formals ps).map Prod.fst := (formalNames slot saved dst).2.1
  rw [show (fun i => 6*i+15+steps) = (fun i => 6*i+7+steps+8) by funext i; omega]
  apply forwardReturn (ps := ps) (args := ps) (saved := saved) (ret := voidPtr)
    (ty := intType .s32) (read := .Etempvar dst (intType .s32)) (next := next)
    (out := intValue .s32 answer) (P := Callee.result ref xs ids start needle)
    (t := ⟨fun i => 6*i+7⟩) (a := ⟨fun _ => 20⟩)
    (u := ⟨fun _ => steps⟩) (b := CResource.zero)
    unique absent (fun _ h => h) link
  · intro entered kept
    exact Callee.returnsAt ref xs paid ge a.1 (a.range valid) arg
      (world.unchanged kept) (slice_agrees a (agree.unchanged kept)) xi
  · intro e m entered released f fn k tr v after done le held
    apply consumeValue a (world.unchanged f.entry_preserves) consumer done held
    have silent := done.1
    subst tr
    exact ⟨rfl,done.2.2.1,_,temp_exact (intType .s32) (PTree.gss ..),rfl⟩

end LeanC.Native.SearchBinding

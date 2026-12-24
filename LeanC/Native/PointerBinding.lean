import LeanC.Native.SearchBinding

/-! Lower only an admitted binding. The source proof fixes the formal
order, provider slot, live slice, saved address and consumer. -/
namespace LeanC.LocalBinding.Pointer
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.LibcScan
open LeanC.Native LeanC.Native.Resource LeanC.Native.Heap LeanC.Native.Aggregate
open LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.AST (cc_default)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable (b : Pointer) {ctx : Nat → ScopedDraft b.scope}

def savedId := tempId b.saved.toNat
def destination := tempId (b.saved.toNat + 1)

def consumeCode (u : PointerUse) (saved dst : CompCert4Lean.Common.AST.ident) : statement :=
  match u with
  | .isNull => .Sset dst (Native.GuardedRead.test saved)
  | .readByte => Native.GuardedRead.code saved dst

def consumeSteps (u : PointerUse) : Nat :=
  match u with
  | .isNull => 1
  | .readByte => 2

def next := consumeCode b.use b.savedId b.destination
def steps := consumeSteps b.use

def lower (_ready : b.Prepared ctx) :=
  SearchBinding.caller b.ref.toNat b.savedId b.destination b.next

def cost := Resource.costs ⟨fun n => 6*n+15+b.steps⟩ ⟨fun _ => 40⟩ CResource.zero

def prototype := Ctypes.type.Tfunction (LibcFunction.params.map Prod.snd) (intType .s32) cc_default

structure Implements (fn : function) : Prop where
  code : ∃ ctx, ∃ ready : b.Prepared ctx, fn = b.lower ready
  signature : type_of_fundef (.Internal fn) = prototype
  installed : ∀ layouts, let p := functionImage (LibcFunction.definition b.ready) (Static.poolId 0 b.ref.toNat) layouts
    (∃ m, Genv.init_mem (Static.image p) = some m) ∧
      SearchBinding.Linked b.ref.toNat b.ready (globalenv p)
  runs : ∀ ge, SearchBinding.Linked b.ref.toNat b.ready ge →
    ∀ {n start : Nat} {xs : Bytes n} {h : CHeap scalarTarget} {count needle : Int}
      {w : Contents} {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
      {ids : Blocks} {m : mem},
    ValidContents h w → LibcDifference.Slice w ref start xs → InRange .s32 needle →
    Realizes h ids m → Agrees h w ids m →
    ∃ z visits reads, b.runs w ref start xs needle ⟨(),needle,z,needle,visits,reads⟩ ∧
      (b.spec start xs needle).ensures () needle z needle ∧
      (b.spec start xs needle).history ⟨(),needle,z,needle,visits,reads⟩ ∧
      ∀ xi : ExternalCalls, Returns standard b.cost n xi ge (.Internal fn)
        (LibcFunction.arguments (ids ref.id) start n needle) m (SearchBinding.result m z)

theorem consume_correct (u : PointerUse) (saved dst : CompCert4Lean.Common.AST.ident)
    {n : Nat} (xs : Bytes n) (needle : Int) :
    SearchBinding.Consumer saved dst (memchr xs needle).isNone
      (convertInt .u8 needle) (u.value xs needle) (consumeCode u saved dst)
      (Resource.costs ⟨fun _ => consumeSteps u⟩ CResource.zero CResource.zero) := by
  cases u with
  | isNull => exact SearchBinding.nullConsumer _ _ _ _
  | readByte => exact SearchBinding.readConsumer _ _ _ _

theorem lowering (ready : b.Prepared ctx) : b.Implements (b.lower ready) := by
  refine ⟨⟨_,ready,rfl⟩,rfl,fun layouts => ⟨function_initialized _ _ _,
    function_resolves (fn := LibcFunction.definition b.ready) rfl layouts (PTree.gempty _ _)⟩,?_⟩
  intro ge link n start xs h count needle w ref ids m ok a arg world agree
  have source := b.source ready ok a arg
  obtain ⟨⟨_,c,z,t,visits,reads⟩,run,_,same⟩ := source.covers () needle rfl
  change c = needle at same
  subst c
  have eq : z = b.use.value xs needle ∧ t = needle := source.ensures _ run
  obtain ⟨value,final⟩ := eq
  subst z t
  exact ⟨_,_,_,run,source.ensures _ run,source.history _ run,fun xi =>
    SearchBinding.execute _ _ _ b.ready link ok a arg world agree xi (consume_correct b.use b.savedId b.destination xs needle)⟩

end LeanC.LocalBinding.Pointer

import Tests.TestImportProviders

/-! Construct the client from executable provider bindings. Implementations
supply selectors once. Clients see only the binding type. -/
namespace TestImportBuilder
open LeanC LeanC.Clight LeanC.Contracts.Scalar TestContractRegistry.Narrowing
open TestMultiImport TestImportProviders

def bindProvider (cast : Bool) (bound : Nat) : Binding (provider cast bound) 0 identitySpec := by
  cases cast
  · exact ⟨_,_,_,_,body,admitted,rfl,TestImportProviders.published false bound,
      fun xs ok => ⟨⟨xs,ok⟩,rfl⟩⟩
  · exact ⟨_,_,_,_,TestLibraryContract.alternative,TestLibraryContract.checked.prepared,rfl,
      TestImportProviders.published true bound,fun xs ok => ⟨⟨xs,ok⟩,rfl⟩⟩

def resolve (a b : Bool) (bound : Nat) (i : Bool) :
    Binding (providers a b bound) (position i) identitySpec := by
  cases i
  · let f := bindProvider a bound
    exact f.transport (f.found.trans (CProgram.host_lookup (provider b bound) f.found).symm)
  · apply (bindProvider b bound).transport
    have moved := (provider a bound).library_lookup (provider b bound) 0
    cases a <;> exact moved.symm

/-- Each use names a slot. The cost includes every use of that slot. -/
def buildAt (a b : Bool) (z : Int) (fits : IntegerModel.InRange .s32 z) (uses : List Bool)
    (valid : uses ≠ [] → IntegerModel.convertInt .u8 z ≠ 0) :
    Entry (providers a b (3 + 4 * uses.length)) (uses.map position) (3 + 4 * uses.length)
      (IntegerModel.convertInt .s32 (IntegerModel.convertInt .u8 z)) :=
  buildChain (TestImportProviders.checked a b (Nat.le_add_right _ _)) (resolve a b _)
    z fits uses valid (accepts a b (Nat.le_add_right _ _))

def build (a b : Bool) (uses : List Bool) :
    Entry (providers a b (3 + 4 * uses.length)) (uses.map position) (3 + 4 * uses.length) 1 :=
  buildAt a b 257 (by decide) uses (fun _ => by decide)

/-- A common cap of 11 leaves each implementation's actual cost intact. -/
theorem price :
    CFunc.returnWork (build false false [true,false]).e 0 = 9 ∧
    CFunc.returnWork (build false true [true,false]).e 0 = 10 ∧
    CFunc.returnWork (build true true [true,false]).e 0 = 11 :=
  ⟨rfl,rfl,rfl⟩

/-- No provider consumes the converted zero. The return still pays
for both conversions but needs no parameter cells. -/
theorem empty :
    let entry := buildAt false true 256 (by decide) [] (fun h => (h rfl).elim)
    entry.x () = 0 ∧ exprCalls entry.e = [] ∧ CFunc.returnWork entry.e 0 = 3 ∧
      exprMemFn entry.e 0 = 0 :=
  ⟨rfl,rfl,rfl,rfl⟩

end TestImportBuilder

import LeanC.Native.StaticConstruction
import CompCert4Lean.Cfrontend.Csyntax

/-! Domain of the first printing experiment. One public main, no data
or layouts, and a defined signed int expression. Membership is independent
of the printer. The target uses the pinned x86-64 Linux integer model. -/
namespace LeanC.Printer
open LeanC.Native LeanC.Native.Static
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Lib.Maps

inductive Signed : expr → Int → Prop
  | literal {z : Int} (fits : Fits z) : Signed (integerLiteral .s32 z) z
  | add {a b x y} (l : Signed a x) (r : Signed b y) (fits : Fits (x+y)) :
      Signed (.Ebinop .Oadd a b (intType .s32)) (x+y)
  | cast {a x} (arg : Signed a x) : Signed (.Ecast a (intType .s32)) x

/-- The sole declaration uses the existing registry's first global.
The C identifier main has this binding in the restricted reader. -/
def entryBody (body : statement) : program :=
  let name := poolId 0 0
  ⟨[(name,.Gfun (.Internal (Main.functionOf [] body)))],
    [name],name,[],PTree.empty _,rfl⟩

def entry (e : expr) : program := entryBody (.Sreturn (some e))

def Printable (code : program) := ∃ e z, code = entry e ∧ Signed e z

/-- C's minus is an operator. Spell the lower endpoint using only
representable positive tokens and signed arithmetic. -/
def typedLiteral (z : Int) : Csyntax.expr :=
  let ty := intType .s32
  let positive := fun n => Csyntax.expr.Eval (.Vint (word n)) ty
  if z = -2147483648 then
    .Ebinop .Osub (.Eunop .Oneg (positive 2147483647) ty) (positive 1) ty
  else if z < 0 then .Eunop .Oneg (positive (-z)) ty
  else positive z

def typedEntry (a : Csyntax.expr) : Csyntax.program :=
  let name := poolId 0 0
  ⟨[(name,.Gfun (.Internal ⟨intType .s32,CompCert4Lean.Common.AST.cc_default,[],[],.Sreturn (some a)⟩))],
    [name],name,[],PTree.empty _,rfl⟩

end LeanC.Printer

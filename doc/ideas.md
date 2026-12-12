

## Proofs

In the spirit of Lean it is reasonable to have the compiled program to produce correct C program. It is easy to require that Abstract Syntax Tree (AST) is correct by imposing correct types. However, there are some subtleties that does not have to be encoded purely in types. For example, the identifier within the scope, say, the name of the field in the structure. Such name can potentially be arbitrary encoded (say, meaningfull name), and we need to ensure that the names within structure is unique. Conceptually we need a proof that the name is unique. Additionally, when referring to the identifier within the structure we also have to be sure it exists withihn structure scope.

Currently, the idea is to have all C language concepts as Lean types, and restrictions applied by the classes. In this way the Lean compiler complains that the type cannot be synthesized. We need to check whether this can be implemented cleaner.

## Program is a proof of specs

The intent is for construction in Lean to establish the stated guarantees. Each instance used for typing must carry or derive the semantic fact its users rely on. A certified program pairs executable data with a proof about that data. The emitter lowers the data to CompCert Clight. Target theorems refer to that AST and CompCert’s evaluation and memory rules under the stated assumptions. A C printer is an optional interface.

Every certified expression must carry time and memory bounds. Its context can require additional resources. A constructor combines the guarantees of its operands and accounts for its own work. In `a + f(x)` this includes evaluating `a`, evaluating the arguments, executing the callee and adding the results. The cost of a call can depend on the actual input. The function contract must justify that dependence. The same reasoning applies when a call occurs deeper in an operand or only on a selected branch.

The result and all resource claims must hold together on the same executions. A resource extension supplies its interpretation and proofs of the composition rules. The implementation must show how the selected target realizes any lower-level guarantee. A missing proof prevents certification under that contract. [Expression resource proofs](complexity_extensibility.md#resources-at-expression-construction)

Today `ProgramMeetsSpec` proves properties of the entry name, represented calls and declared costs. A fully verified program also needs scope, layout, memory safety, functional correctness and emission theorems. The current milestone establishes these obligations first for expressions. The publication goal is to release an algorithm's checked mathematical construction and production implementation together. [Roadmap](roadmap.md) · [Publication plan](complexity_extensibility.md)

## Scopes and types

we have a block of file scope similar to C structure or union, where we can have ordered list of types. The order of appearance is the identity of identifier. In terms of production one may have a simple rule like "id_#" or formally just a list of identifier strings. The two approaches require a specific types that can potentially store different information. So we should have a (CScope Flavor) as a class with Flavor type being responsible for actual production and storage of additinal information.
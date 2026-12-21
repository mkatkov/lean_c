# Working on LeanC

LeanC is a scientific research project. The goal is a principled system in which constructing a program establishes its specification. There is no commercial deadline that justifies a workaround. Leave a gap explicit when the proposed solution would weaken the design.

Read [the project intent and constructor checklist](doc/ideas.md) and check the [current milestone](doc/expression_hardening.md) before changing a proof or constructor.

For C output, follow the [verified printer roadmap](doc/roadmap.md#verified-c-printer-in-lean) and [preservation contract](doc/clight.md#output-after-clight). The deliverable is portable ISO C source. Implement the printer and its proof in Lean. Take executable content only from the delivered Clight program, retain its source and implementation evidence, and state which C implementations the proof covers.

## How to choose the next step

- Before implementing, including on autonomous continuations, state the mathematical question, the existing rule that should answer it, and what evidence would settle it. Check whether the previous step changed the answer.
- If the next case seems to need another representation, lowering traversal or proof for a particular combination of operands, stop expanding cases. Identify the missing general rule or give a counterexample showing why the existing rule cannot suffice. Explain the issue and the alternatives. Do not add a parallel implementation just to close a roadmap item.
- Use small examples to challenge a claim. A successful example establishes only its stated scope. A counterexample or a precisely identified missing premise is useful progress. Keep an experiment separate from the public construction interface.
- Conserve the owner's time and tokens. Check the smallest relevant theorem while exploring. Reuse prior evidence where its dependencies are unchanged. Run the appropriate integration checks before claiming completion. If the next iteration would repeat the same argument without reducing an open question, report that and reassess the approach.

## Construction and lowering

Reuse the existing LeanC declarations, instances and `CResource` rules. Derive time and memory at construction, including calls inside operands. The context can add other resources. Prove computational complexity in LeanC before lowering. Prove correctness of the actual Clight code separately. A precise hardware timing claim requires its own resource and model.

Keep construction and lowering separate. The source constructor computes the resources and proves the context's requirements before any lowering is requested. A missing proof must prevent code production in that context. Never silently relax a requirement, require the author to recount operations, or substitute a later export check. Prove the lowering once for the whole admitted family so its users need no Clight proofs.

When the intended guarantee is unclear, state your interpretation and ask the project owner before changing the design.

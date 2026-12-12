# Working on LeanC

Read [the project intent and constructor checklist](doc/ideas.md) and check the [current milestone](doc/expression_hardening.md) before changing a proof or constructor.

Reuse the existing LeanC declarations, instances and `CResource` rules. Derive time and memory at construction, including calls inside operands. The context can add other resources. Prove computational complexity in LeanC before lowering. Prove correctness of the actual Clight code separately. A precise hardware timing claim requires its own resource and model.

When the intended guarantee is unclear, state your interpretation and ask the project owner before changing the design.

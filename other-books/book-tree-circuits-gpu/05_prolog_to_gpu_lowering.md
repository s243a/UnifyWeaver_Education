<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 5: Prolog to GPU, a three-tier lowering

**Status:** outline.

## Purpose

Show how the student, the objectives and the re-ranker of chapters 2-4 are written once as Prolog
declarations, evaluated exactly in SWI-Prolog, and lowered to a Python module that runs on JAX or
PyTorch, on the CPU or a GPU. The chapter's design argument: a small vocabulary of array operations
in three tiers, and loops declared rather than derived from recursion.

## Sections

1. **The convention.** A spec is a file of clauses read as data; an SWI reference evaluates it; a
   generator emits a Python module from the same clauses, with a hash of the spec; anything
   unsupported raises an error and is never repaired. (Shared with the declarative-model targets.)
2. **First slice: the re-ranker as declarations.** `edge_weight/3`, `leak_weight/3`, `readout/4`,
   `prior/2`, `normalize/2`, `setting/2`, `reranker/3`; an exact tree solve in SWI by one pass up and
   one pass down.
3. **Three tiers.**
   - *Elementwise expressions:* a rule whose body binds per-row inputs and ends in one `is`.
   - *Declared whole-array steps:* gather, segment sum, reductions, matrix product, softmax, top-k;
     each one call in JAX and one in PyTorch.
   - *Named kernels:* anything with a loop or a schedule, implemented once per backend.
   Why not full Prolog semantics, and why not kernels only: the parts that changed between
   experiments were the elementwise rules and their wiring; the solve never changed.
4. **Order is declared once.** `axis/2`, `index/4`, `tree/3`; positions travel through the
   declaration, which the check proves by shuffling the order handed to Prolog.
5. **Declared sweeps.** `sweep_up/4` and `sweep_down/4`: a pass over the tree's levels whose step is
   an ordinary spec rule. With them the tree solve and the hop kernel become spec rules. The level
   schedule is derived in SWI and exported.
6. **Conjugate gradients over a lowered operator.** `leaky_matvec` written in the spec;
   `solve_cg(Rule, Args, Diagonal, B, X)` for any symmetric positive-definite operator given as a
   rule.
7. **Implicit gradients.** The gradient of a linear solve is one more solve: JAX's
   `custom_linear_solve`, and a 15-line `implicit_solve_torch` for PyTorch.
8. **A declared loop.** `pack/2`, `unpack/2`, `iterate/6`, `linear_solve/5`; conjugate gradients
   written in the spec; `iterate` is `jax.lax.while_loop` on JAX and a plain loop elsewhere.
9. **Parameters, objectives and the update loop.** `param/3` with constraints, `optimizer(adam)`,
   `train(Rule)`; static shape checks with `signature/2`.
10. **Parity as the test of a lowering.** Three answers per case (sparse reference, SWI, generated
    JAX/PyTorch), on a random tree and the real tree.
11. **What is still open.** Higher-order goals, per-item convergence, moving the work into the
    compiler, a million folders.

## Key results, as the sources state them

| Result | Value |
| --- | --- |
| Spec size after the declared loop | 50 rules and 24 array goals |
| `solve_leaky_lowered`, real tree (6,174 folders, 15 levels), largest difference SWI / JAX / PyTorch | 8.7e-19 / 8.7e-19 / 8.7e-19 |
| `hop_lowered`, real tree, lowered minus hand-written kernel, JAX / PyTorch | 0 / 0 |
| `rerank_graph_cg` against the sparse factorization, SWI / JAX / PyTorch | 7.0e-11 / 2.4e-10 / 2.4e-10 (tolerance 1e-8) |
| PyTorch gradient through the iterations vs implicit, peak memory | 2,638 MB → 276 MB |
| Same, time and operator applications | 2.6 s with 25 → 1.8 s with 50; gradients agree to eleven digits |
| Array checks on the GPU (`results_prolog_arrays_gpu.json`) | passed; worst graph-with-extra-edges difference about 2.4e-10, all others at or below about 1.4e-14 |

## Sources

- Prototype README: [the re-ranker as Prolog, plan][plan1] and [results][res1], [second slice][slice2], [lowering: what to build][lowering], [array steps][arrays], [remaining hand-written pieces][remaining], [the solve and the hop kernel][sweeps], [conjugate gradients][cg], [implicit gradient and a declared loop][implicit]
- [`prolog/model_spec.pl`][spec], the spec itself
- [`prolog/TODO.md`][todo], what is still open, with why each was left and how it would be done
- [Declarative model status][dmstatus] on `main`: how a Prolog-specified model is compiled and trained
- [GPU array-check results][gpujson] from the card

## To write

- Walk one rule through all three answers: the Prolog clause, the SWI evaluation, the generated JAX line.
- Contrast with the WAM route in [Book 17](../../book-17-wam-target/README.md): there the compiler
  lowers Prolog's control; here control is declared and only data flow is lowered.

[plan1]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3482
[res1]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3548
[slice2]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3708
[lowering]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3873
[arrays]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4032
[remaining]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4181
[sweeps]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4312
[cg]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4438
[implicit]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4547
[spec]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/prolog/model_spec.pl
[todo]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/prolog/TODO.md
[dmstatus]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/DECLARATIVE_MODEL_STATUS.md
[gpujson]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/results_prolog_arrays_gpu.json

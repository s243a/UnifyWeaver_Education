<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 8: Demonstrated vs design

**Status:** outline.

## Purpose

One honest ledger, in the style of the plawk book's last chapter: what has been run and on what,
what is design only, and the open questions a reader could take up.

## Sections

1. **Demonstrated** (run, with results in the sources)
   - The student and every re-ranker of chapters 2-4, on WordNet nouns with MiniLM vectors, CPU.
   - The re-ranker, student, objectives and their join written in Prolog, run in SWI-Prolog and
     lowered to JAX and PyTorch, agreeing to rounding on the random and real trees.
   - The tree solve and hop kernel as declared sweeps; conjugate gradients as a declared loop with
     an implicit gradient.
   - Parity of the lowered code on the GPU on the random-tree fixture.
   - The resident training loop's checks and throughput on the GPU (draft PR #4487).
   - 16-bit accuracy on the CPU; the cost model fitted on one machine.
   - 16-bit on the GPU on random trees up to 4,000,000 folders, with the largest batch and peak memory
     per variant under a fixed memory cap.
   - A short training run on the CPU in 32-bit and mixed 16-bit, and an accounting of where a training
     step's memory goes.
2. **Design or not yet run**
   - Moving the lowering into the compiler beside the declarative-model targets.
   - Joining the re-ranker spec to the resident training loop; epochs, held-out selection and
     checkpoints declared.
   - The bounded local solve for a million folders.
   - Precision checks on the trained checkpoint on the GPU; end-to-end training on the GPU; the
     training step's peak memory on the card; full-length reduced-precision training with several
     seeds.
   - A fix for fp16 as lowered on trees with folders of more than 255 neighbours (computing the
     network in 32-bit worked as an experiment and is not in the code).
   - The batched conjugate-gradient fix for rows of zeros on the GPU (fixed and checked on the CPU;
     chapter 5, section 5.8).
3. **Open questions**
   - Combining the degree leak, the folder prior and the combined softmax.
   - Where the fat tail comes from.
   - Multi-parent structure on a graph with far more extra parents.
   - A mix weight per item.
   - An any-parent loss in the student.
   - Higher-order goals and per-item convergence in the lowering.
4. **Limits:** one dataset, one embedding model, one student architecture, one machine.

## Sources

- [Re-ranker theory and results, "Open questions" and "Limits"][design]
- [Prolog TODO][todo]
- [Prototype README, "Limits"][limits]
- [GPU cost model, "Caveats"][costmodel]
- [Resident loop README, "Not done"][impl]

## To write

- Date the ledger and re-check each line against the sources at the time of writing; several items
  are moving weekly.

[design]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/design/TREE_RERANKER_THEORY_AND_RESULTS.md#open-questions
[todo]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/prolog/TODO.md
[limits]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4981
[costmodel]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/proposals/GPU_TREE_DISTANCE_COST_MODEL.md#caveats
[impl]: https://github.com/s243a/UnifyWeaver/blob/42852ede273ee9cf3e5690e99d155940b9759d20/examples/declarative_model_demo/README.md

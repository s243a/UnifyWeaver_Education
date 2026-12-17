<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Book: Trees, Circuits and GPUs

Re-ranking a folder tree as a resistor network, and lowering the model from Prolog to JAX and PyTorch.

## Status: 📝 Outline

Mostly an **outline**. Chapters 2 and 5 are written out as drafts; each other chapter page states its
purpose, lists its sections, collects the key results with the numbers exactly as the sources state
them, and links the sources pinned at a commit. Those chapters will be written from the sources later. Where a source is a draft pull request,
the link is to that pull request's head commit at the time of writing, so it keeps working after the
branch moves or is deleted.

All results here come from public or synthetic data: WordNet 3.0 nouns with MiniLM vectors for the
re-ranker, random and generated trees for the GPU and parity checks, and synthetic examples in the
resistor workbook.

## The arc

A *student* model reads an item's text and scores every folder in a tree. When it is wrong it is
often near the right folder, so a *re-ranker* moves score along the tree. Chapters 1-3 set up the
problem and show that the useful re-rankers are resistor networks: score is injected as current,
leaks to ground, and is read out where it lands. They also tell the story of one fitted number, an
exponent of about 2, that turned out not to be a law. Chapter 4 compares the students and
re-rankers and says what is left in the tail. Chapters 5-7 take the same model from Prolog
declarations to code that runs on a GPU: a three-tier lowering, a training loop that stays on the
device, and what it costs in time, memory and precision. Chapter 8 is the ledger of what was run
against what is design.

A habit runs through the sources and should run through the book: each experiment's plan was
committed before it was run, and the results say plainly where the plan's reasoning failed.

## Contents

1. [Introduction: filing items into a tree](01_introduction.md) - the problem, the public setup, and how the experiments were run - *outline*
2. [Folder trees as circuits](02_folder_trees_as_circuits.md) - the resistor analogy, the hop kernel, the leaky network, the per-hop factor, the voltage and current models - *draft*
3. [What a fitted exponent means](03_what_a_fitted_exponent_means.md) - three proposed reasons for an exponent near 2, and why it was standing in for a prior on where weight lands - *outline*
4. [The student and the re-ranker](04_student_and_reranker.md) - the margin loss, the re-rankers compared, the combined softmax, and the tail that no re-ranker shortens - *outline*
5. [Prolog to GPU: a three-tier lowering](05_prolog_to_gpu_lowering.md) - elementwise rules, declared array steps, named kernels, declared sweeps and loops, implicit gradients, the shape checker, parity - *draft*
6. [Training on the device](06_training_on_the_device.md) - the resident training loop, step-for-step CPU and GPU agreement, what the loop refuses, throughput - *outline*
7. [GPU cost and precision](07_gpu_cost_and_precision.md) - a cost model for CPU and GPU placement, memory at a million folders, and 16-bit results - *outline*
8. [Demonstrated vs design](08_demonstrated_vs_design.md) - what has been run, what is design, and the open questions - *outline*

## Prerequisites

- Linear algebra: sparse matrices, the graph Laplacian, solving a linear system.
- Basic probability: softmax, cross-entropy, KL divergence.
- Reading Prolog. The sibling [Book 11: Prolog Target](../../book-11-prolog-target/README.md) and
  [Book 18: Graph Algorithms](../../book-18-graph-algorithms/README.md) help.
- Optional: JAX or PyTorch, to run the lowered code; SWI-Prolog 9, to run the reference.

## Main sources

| Source | What it holds | Pinned at |
| --- | --- | --- |
| [Re-ranker theory and results][design] | the model, the reasoning and the headline results for chapters 2-4 | UnifyWeaver PR #4478, `57aea21` |
| [Prototype README][proto] | every table, each plan as committed before its run, the lowering and precision results | UnifyWeaver PR #4478, `57aea21` |
| [Prolog TODO][todo] | what is still open on the Prolog side | UnifyWeaver PR #4478, `57aea21` |
| [GPU cost model][costmodel] | the CPU/GPU crossover model fitted to a benchmark | UnifyWeaver `main`, `3c1036a` |
| [Resident training loop proposal][resident] | the design of the on-device loop | UnifyWeaver PR #4474, `8eb8e41` |
| [Resident loop README][residentimpl] | the implementation's checks and throughput | UnifyWeaver PR #4487, `42852ed` |
| [Resistor analogy theory][resistor] and [workbook][workbook] | when uncertainties combine in series or parallel, with runnable checks | SciREPL-Catalog PR #16, `d1c86d6` |

## See also

- [Semantic Geometry](../book-semantic-geometry/README.md), especially chapters 5 (tree algorithms) and 8 (hierarchical structure).
- [Book 14: AI Training](../../book-14-ai-training/README.md) for distillation and embedding providers.
- [Book 17: WAM Target](../../book-17-wam-target/README.md) for UnifyWeaver's other route from Prolog to native code.

[design]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/design/TREE_RERANKER_THEORY_AND_RESULTS.md
[proto]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md
[todo]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/prolog/TODO.md
[costmodel]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/proposals/GPU_TREE_DISTANCE_COST_MODEL.md
[resident]: https://github.com/s243a/UnifyWeaver/blob/8eb8e41e1e096d7a76b25367b281d98c3be47d10/docs/proposals/RESIDENT_TRAINING_LOOP_PROPOSAL.md
[residentimpl]: https://github.com/s243a/UnifyWeaver/blob/42852ede273ee9cf3e5690e99d155940b9759d20/examples/declarative_model_demo/README.md
[resistor]: https://github.com/s243a/SciREPL-Catalog/blob/d1c86d6fb4a4e83c4401973c47424aa9fe3d23c9/docs/resistor-analogy-theory.md
[workbook]: https://github.com/s243a/SciREPL-Catalog/blob/d1c86d6fb4a4e83c4401973c47424aa9fe3d23c9/drafts/resistor-analogy/README.md

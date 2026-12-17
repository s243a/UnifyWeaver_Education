<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 6: Training on the device

**Status:** outline. The sources are a draft proposal (PR #4474) and a draft implementation
(PR #4487); neither is merged.

## Purpose

Show what it takes to keep a whole student-teacher training step on the GPU, what the Prolog had to
start declaring for that, and how the loop is checked against the SWI reference step for step.

## Sections

1. **What one step computes.** Sample queries, score their candidates with the student, compute exact
   integer tree distances to the true folder, form the teacher's `softmax(−d/τ)`, take the loss and
   its gradient, update the parameters. Tree, data, PRNG key, parameters and optimizer state stay
   resident; the host reads back a loss history once per chunk.
2. **What the Prolog declared, and what it did not.** It declared what one step computes but nothing
   about the loop: no optimizer, batch, seed, step count, readback interval or run command.
3. **The smallest additions.** In the spec, in the run request, and as runner options; the run record.
4. **Preparing the tree.** A forest becomes one tree with a super-root, prepared in integers only;
   distances within a tree are unchanged.
5. **The checks.** Distances against the SWI reference, the device teacher against SWI, GPU against
   CPU step for step, SWI replay of every sampled batch, the clamp, held-out KL.
6. **What the loop refuses.** Input tables, non-finite values, saved weights; each guard removed in
   turn to show a test fails.
7. **Throughput.** GPU against JAX on the CPU, float32 and float64.
8. **Joining the re-ranker spec.** The Prolog TODO plans to join chapter 5's spec to this loop rather
   than write a second one.

## Key results, as the sources state them

| Result | Value |
| --- | --- |
| Checks on the small fixture (15 folders, 200 steps, float64) | all 20 pass on the GPU and in CPU test mode |
| GPU vs CPU process, step for step | parameters identical at every step; losses within 6.7e-16 relative |
| Pinned CPU/GPU tolerance, float64 | 1e-12 relative |
| SWI replay of all 200 sampled batches | loss within 3.3e-16; gradient vs central difference within 2.4e-10 |
| Guard tests | 21, all pass on GPU and CPU; 14 guards each removed in turn, and a test failed every time |
| Throughput, 2,000 folders, K = 2,000, B = 256 | GPU float32 450,140 to 943,999 queries/s; CPU float32 37,999 to 39,868 |
| GPU memory, XLA peak | 134 MB float32, 209 MB float64 |
| float32 across devices | held-out KL differs by 4.8e-7 at step 0; no step-for-step check or pinned tolerance yet |

Hardware for the throughput table, as the source states it: GTX 1660 SUPER against JAX on the CPU of
an i7-10700KF under WSL2.

## Sources

- [Resident training loop proposal][proposal] (PR #4474), design only
- [Resident loop README][impl] (PR #4487): checks, guards, throughput
- [`resident_train.py`][code] and [`declarative_model_jax.pl`][jaxgen] (PR #4487)
- [Prolog TODO, "Training"][todo] (PR #4478)

## To write

- Re-check both draft PRs before writing; numbers here are from their heads at the pinned commits.
- A diagram of what lives on the device and what crosses to the host per chunk.

[proposal]: https://github.com/s243a/UnifyWeaver/blob/8eb8e41e1e096d7a76b25367b281d98c3be47d10/docs/proposals/RESIDENT_TRAINING_LOOP_PROPOSAL.md
[impl]: https://github.com/s243a/UnifyWeaver/blob/42852ede273ee9cf3e5690e99d155940b9759d20/examples/declarative_model_demo/README.md
[code]: https://github.com/s243a/UnifyWeaver/blob/42852ede273ee9cf3e5690e99d155940b9759d20/examples/declarative_model_demo/resident_train.py
[jaxgen]: https://github.com/s243a/UnifyWeaver/blob/42852ede273ee9cf3e5690e99d155940b9759d20/src/unifyweaver/targets/declarative_model_jax.pl
[todo]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/prolog/TODO.md#training

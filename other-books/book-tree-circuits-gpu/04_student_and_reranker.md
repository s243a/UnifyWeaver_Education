<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 4: The student and the re-ranker

**Status:** outline.

## Purpose

Compare the students and the re-rankers on one footing, say what to take forward, and explain the
fat tail of misses that no re-ranker shortens. The main lesson: the student's loss matters more than
anything done afterwards, and what is left in the tail looks like a limit of what the student sees
in the text.

## Sections

1. **The student's mixing layer.** Heads, items mixed per item, routing temperature, a learned
   temperature that runs to its lower bound.
2. **The loss matters most.** A top-10 margin loss against KL to a hop teacher.
3. **Fixed re-rankers.** The hop kernel and a single leak with the degree × gloss form; both help at
   50 and 120, both cost about a point at hit@10 on the margin students.
4. **Learned edge weights.** Fitting on seen items against fitting on unseen items; a correction per
   edge; an any-parent loss.
5. **The recall curve.** Not one exponential: a two-parameter log-logistic fits to about one point.
   Not a flat floor; a background node does not help.
6. **The two-leak mix.** Gives back hit@10 on the margin students, does not shorten the tail.
7. **The combined softmax.** `z(f) = w1·log q(f) + w2·log hop(f) + w3·log laplace(f)`, three weights,
   convex, fitted on held-out items (the selection model of the companion project
   auto-search-grammar, re-implemented from its definition). Hop carries the head, the Laplacian the
   long lists.
8. **A degree leak and a folder prior.** A single leaky solve with leak ∝ n^0.5 is level with the
   combined softmax.
9. **Where the tail comes from.** Five changes that failed to shorten it; why redistributing the
   student's own scores cannot reach items found late.
10. **What to take forward.**

## Key results, as the sources state them

Fresh split, no re-ranker:

| Student | hit@10 | hit@50 | hit@120 | List for 90% reliable recall |
| --- | --- | --- | --- | --- |
| KL only | 70.3 | 85.8 | 91.4 | 114 |
| margin only | 83.1 | 91.7 | 94.5 | 44 |
| KL + margin | 82.3 | 91.4 | 94.6 | 48 |

Re-rankers, hit@10 / 50 / 120 on test:

| Student | None | Combined softmax | Combined + folder prior | One leaky solve, leak ∝ n^0.5 |
| --- | --- | --- | --- | --- |
| KL only | 70.3 / 85.8 / 91.4 | 71.8 / 87.6 / 93.3 | 72.6 / 87.9 / 93.5 | 72.3 / 88.7 / 93.8 |
| margin only | 83.1 / 91.7 / 94.5 | 83.5 / 93.1 / 95.7 | 84.1 / 93.1 / 96.1 | 83.3 / 93.3 / 96.4 |
| KL + margin | 82.3 / 91.4 / 94.6 | 82.8 / 93.0 / 96.0 | 82.9 / 93.0 / 96.0 | 82.2 / 93.2 / 96.1 |

Other headline numbers:

| Result | Value |
| --- | --- |
| Margin loss, original split | list for 90% reliable recall 128 → about 45 folders |
| Margin loss worth | about 12 points of hit@10, far more than any re-ranker |
| Hop kernel T = 0.5, gain at 10 / 50 / 120 | KL only +1.0 / +2.3 / +1.9; margin only -1.8 / +0.7 / +1.2 |
| Learned edges fitted on unseen items, margin students, hit@10 | +1.0 to +1.2 over the fixed form |
| Combined softmax over hop kernel, hit@10 | +0.5 [-0.2, +1.2], +2.1 [+1.5, +2.8], +1.4 [+0.9, +2.0] |
| Single exponential fit to the miss curve | misses by 4 to 6 points; log-logistic fits to about 1 |
| Uniform floor of the fitted size at 2,048 folders | would leave 3 to 4.5% missed; 0.1 to 0.6% are |
| Background node spread by folder size | lowers recall by up to 6 points |
| Two-leak mix, miss at 120 | single → mix: 7.6 → 7.3, 4.5 → 4.2, 4.3 → 4.2 |
| Any-parent scoring on two-parent items | worth 11 to 14 points of hit@10; any-parent *loss* changes nothing measurable |

Plots: [miss rate against list size][recallplot], [re-rankers compared][rerankplot].

**What to take forward** (from the design note): train the student with the top-10 margin loss;
re-rank with a leaky solve plus a mild pull toward busy folders; fit anything that reads the
student's scores on items the student did not train on.

## Sources

- [Re-ranker theory and results, "Results" and "Open questions"][design]
- Prototype README: [second sweep (k)][ksweep], [recall by list size][recall], [routing temperature][temp], [margin loss][margin], [fresh split][fresh], [learned edges][learned], [fat tail and background node][tail], [combined softmax][softmax], [flattened input and nonlinear leak][flat]

## To write

- Make the limits explicit: one dataset, one embedding model, one student architecture; selection on
  held-out hit@50; test items scored more than once, so differences of a few tenths are not findings.

[design]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/design/TREE_RERANKER_THEORY_AND_RESULTS.md#results
[recallplot]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/plots/recall_curve.png
[rerankplot]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/plots/rerankers.png
[ksweep]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L55
[recall]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L113
[temp]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L400
[margin]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L506
[fresh]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L885
[learned]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L1209
[tail]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L1550
[softmax]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L1859
[flat]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3395

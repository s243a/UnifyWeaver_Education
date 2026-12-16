<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 2: Folder trees as circuits

**Status:** outline.

## Purpose

Show that every re-ranker in the book is a linear kernel on the tree, and that the useful ones are
resistor networks. Build the reader's intuition for leaks, conductances and readouts from the general
resistor analogy first, then apply it to the folder tree.

## Sections

1. **The resistor analogy in general.** Independent estimates of one target combine in parallel
   (precisions add); independent inputs to a sum combine in series (variances add); probabilities of
   events follow neither rule, but their logarithms do. Further dictionaries: estimates as voltage
   sources, log-probability resistance for reliability networks, random walks whose hitting
   probabilities are voltages, probability trees where a path is a series circuit of surprisals. It
   is an analogy of algebra, not of physics. (From the SciREPL resistor workbook and its theory notes;
   this section can borrow the workbook's runnable checks.)
2. **A re-ranker is a kernel on the tree.** `score(f) = Σ_f' q(f') · K(f | f')`.
3. **The hop kernel.** `K ∝ r^hops(f, f')`, `r = exp(-1/T)`. No all-pairs table: two passes over the
   tree (leaves to root, root to leaves) give the exact sum in time linear in the number of folders.
4. **The leaky network.** Each edge has a conductance `c`, each folder a leak `g` to ground. Inject
   `q` as current: `(L(c) + g·I) v = q`, `score = g · v`. Scores sum to 1. A large leak keeps weight
   close; a small leak lets it travel.
5. **The per-hop factor.** `factor ≈ c / (g + Σc)`; with unit conductances it falls as `1 / (g + n)`.
6. **Why the two families differ.** The hop kernel is a network whose leak at a folder with `d`
   neighbours is `(1 - r)(1/r - (d - 1))`, negative at a busy folder, which no passive network can
   have. So neither can be tuned into the other.
7. **Resistance from degree, and a semantic term.** `R = sqrt((n1² + n2²) / E[n²])`, and
   `c = ((n1² + n2²) / E[n²])^(-α/2) · (0.1 + s)^β`. Why this stops a hub from broadcasting.
8. **Readouts: voltage or collected current.** For a fixed network there is one solution; it can be
   read as voltage `V_f` or as collected current `g_f·V_f`. Equal shunts rank identically; unequal
   shunts do not. A fitted exponent means nothing without the readout it was fitted under.
9. **Two ranges.** One leak gives one decay range; the miss curve wants two (about 3 and 50 to 75
   folders). The two-leak mix.
10. **Items as leaves.** An item is a node with one edge that absorbs current, so a folder's leak is
    proportional to its item count.

## Key results, as the sources state them

| Result | Value |
| --- | --- |
| Per-hop factor estimate against the learned network | root-mean-square log error 0.06 |
| Leak's share of the denominator on the learned network | 60 to 89% |
| Weight kept on the 167-neighbour folder | hop kernel 3%; degree form 36 to 80% |
| Voltage vs current readout, unequal shunts | top-10 sets differ on 97 to 100% of items |
| Reading voltage on a network tuned for current | costs 12 to 24 points of hit@10 |
| Network retuned for voltage | within a point, with shunts that shrink with degree (γ = -1) and an edge penalty of 2 |
| Two-leak mix chosen on held-out | `w = 0.5`, short leak 10 to 30, long leak 0.003 to 0.01 |
| Items as leaves vs uniform leak, hit@10 | +2.4, +0.7, +1.5 (KL only, margin only, KL + margin) |

## Sources

- [Resistor analogy theory notes][resistor] (sections 1, 2, 4 and 6) and [workbook README][workbook]
- [Re-ranker theory and results, "Theory"][design]
- Prototype README: [hop teacher against a leaky spread][hopleaky], [the hop kernel without an all-pairs table][twopass], [voltage against collected current][voltage], [a leak from item counts][itemleak], [two-leak mix][twoleak]
- [Leaky graph diffusion][leaky]: the general operator, its electrical and thermal construction
- [Kernel smoothing theory][kernel]: graph-Laplacian smoothing and Green's functions

## To write

- Draw the five-folder example from chapter 1 as a circuit, with the hop kernel's negative leak shown.
- One figure: weight kept at a hub under the hop kernel, unit network and degree form.

[resistor]: https://github.com/s243a/SciREPL-Catalog/blob/d1c86d6fb4a4e83c4401973c47424aa9fe3d23c9/docs/resistor-analogy-theory.md
[workbook]: https://github.com/s243a/SciREPL-Catalog/blob/d1c86d6fb4a4e83c4401973c47424aa9fe3d23c9/drafts/resistor-analogy/README.md
[design]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/design/TREE_RERANKER_THEORY_AND_RESULTS.md#theory
[hopleaky]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L574
[twopass]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L982
[voltage]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3246
[itemleak]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2970
[twoleak]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L1661
[leaky]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/design/LEAKY_GRAPH_DIFFUSION.md
[kernel]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/proposals/KERNEL_SMOOTHING_THEORY.md

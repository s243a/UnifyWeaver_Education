<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 1: Introduction, filing items into a tree

**Status:** outline.

## Purpose

State the problem the book is about, describe the public setup every later chapter uses, and explain
how the experiments were run, so that later numbers can be read correctly.

## Sections

1. **The filing problem.** A student scores every folder in a tree for an item and the top N are
   shown. The student sees text, not the tree. When it is wrong it is often near: about half of the
   items missed at 120 folders have a top-10 pick within two hops of the right folder. A re-ranker
   uses the tree to move score from where the student put it to nearby folders.
2. **The public setup.** WordNet 3.0 nouns under "whole, unit": 6,174 synsets with children are the
   folders, 21,283 without children are the items, each filed under its first hypernym; maximum depth
   15. 141 further hypernym edges are used only where stated. Item text is "lemmas: definition",
   embedded with `all-MiniLM-L6-v2`, mean pooled, unit length.
3. **The student.** A top-k mixing layer over frozen MiniLM vectors: 64 heads, 12 mixed per item.
   Three training losses: KL to a hop-distance teacher ("KL only"), a top-10 margin loss ("margin
   only"), and both.
4. **How results are reported.** hit@N is the percent of test items whose folder is in the top N.
   The "list for 90% reliable recall" is the first N whose lower bound clears 90%. Differences are
   paired, with 95% intervals over test items. A fresh split keeps held-out and test items unused by
   any earlier choice.
5. **Plans before runs.** Each experiment's plan was committed before it ran; the book keeps the
   distinction between what a plan predicted and what was found, and marks results that were run
   after seeing an earlier one as leads rather than findings.
6. **Map of the book.** The re-ranker (chapters 2-4), then the route from Prolog to the GPU
   (chapters 5-7), then the ledger (chapter 8).

## Key facts from the sources

| Item | Value |
| --- | --- |
| Folders / items | 6,174 / 21,283 |
| Extra parent edges | 141 |
| Maximum depth | 15 |
| Student | 64 heads, 12 mixed per item, frozen MiniLM vectors |
| Missed at 120 with a top-10 pick within two hops | about half |

## Sources

- [Re-ranker theory and results, "The problem"][design]
- [Prototype README, "What was run"][whatrun] and ["Limits"][limits]
- [Embedding student predicates proposal][studentprop], the Prolog declarations for the student
- [Expected tree distance proposal][expected], hop distance as a training and abstention signal

## To write

- A small worked example on a five-folder tree, used again in chapters 2 and 5.
- A figure of the student's miss rate against list size (the prototype's `recall_curve.png`).

[design]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/design/TREE_RERANKER_THEORY_AND_RESULTS.md#the-problem
[whatrun]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4951
[limits]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4981
[studentprop]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/proposals/EMBEDDING_STUDENT_PREDICATES_PROPOSAL.md
[expected]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/proposals/EXPECTED_TREE_DISTANCE_PROPOSAL.md

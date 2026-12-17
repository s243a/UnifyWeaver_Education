<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 3: What a fitted exponent means

**Status:** outline.

## Purpose

A case study in reading a fitted number. Training drove the degree exponent to about 2 in every run.
The chapter follows three proposed explanations, shows which held, and ends with the account the
sources settle on: the steep penalty was standing in for a pull toward busy folders, and a fitted
exponent has to be read together with the readout it was fitted under.

## Sections

1. **The finding.** Training α, β and the leak through the solve (adjoint solve for the gradient,
   checked against finite differences) moves them the same way in every run.
2. **First reason: splitting times specificity.** Two factors of `1/n`. Checked on unseen items:
   specificity runs the other way.
3. **Second reason: oversampling of busy folders.** `L + gI` is symmetric, not the random-walk
   operator; a uniform source gives uniform scores. The needed adjustment is toward busy folders.
4. **Third reason: counting per path.** Parallel paths through a folder grow as about `n²`. Holds in
   part.
5. **What settles it: a prior on where weight lands.** The exponent fixed from 0 to 4; a per-folder
   prior; a leak that grows with degree, `leak(f) = λ·n^γ`.
6. **Routes and landing are separable.** A degree prior with no diffusion, after a uniform-leak solve,
   and as a degree leak.
7. **A learned adjustment, not a base-rate correction.** The readout `log(score) + γ·log(degree)`;
   what likelihood wants against what ranking wants.
8. **The account.** Penalty per hop, pull toward busy folders, and why the learned 2.0 to 2.2 is not
   a separate effect.
9. **Lessons for the reader.** A fitted constant is evidence about the model family it was fitted in;
   change the family (add a prior, change the readout) and the constant moves.

## Key results, as the sources state them

| Result | Value |
| --- | --- |
| Degree exponent α under training | 1 → 2.0 to 2.2 |
| Gloss exponent β under training | 1 → about 0 (-0.3 to +0.2) |
| Leak, fitted on unseen items | 3 or 10 → 4 to 7 |
| Per-hop factor slope on one learned network | -2.04 (conductance alone -2.18) |
| Ideal transfer per child | falls only as about `n^-0.4` |
| Oversampling: adjustment needed (b - a) | +0.79 / +0.83 / +0.79, toward busy folders |
| Path counting: supply vs demand slopes | +2.28 vs +1.41; implies α of about 1.3, about two thirds of the learned value |
| Exponent fixed from 1.5 to 4 | recall moves by 0.1 to 0.4 points; 2 sits on a plateau |
| With a per-folder prior | best α is 0 for two students; flat from 0 to 3 for the third |
| Leak ∝ n^0.5 | best at every α for every student; best edge exponent falls to 0 to 0.6 |
| Held-out hit@50, KL only, α = 0 | 84.05 (uniform leak) → 88.36 (leak ∝ n^0.5) |
| Reliable 90% list, folders (KL / margin / KL + margin) | none 114 / 44 / 48; uniform leak 92 / 34 / 39; uniform leak then degree prior n^0.25: 83 / 31 / 34; degree leak n^0.5: 73 / 31 / 34 |
| Base rate | true folder as about n^0.85; scores give n^0.25 to n^0.35; γ closing the gap 0.50 to 0.62; hit@50 selects 0.25 |
| Effective per-hop slope of the best networks | -0.45 to -0.8 |

Plot: [per-child transfer against the number of children][plot].

## Sources

- [Re-ranker theory and results, "The exponent is learned to be about 2" through "So the account is"][design]
- Prototype README, each plan committed before its run: [effective degree exponent][effexp], [why near 2][why2], [oversampling][oversample], [per path][perpath], [is 2 special][is2], [degree leak][degleak], [leak vs prior][leakprior], [base rate][baserate]

## To write

- Keep the order of discovery; say which tables were run after seeing an earlier result.
- A short sidebar on adjoint gradients through a linear solve, pointing ahead to chapter 5.

[design]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/docs/design/TREE_RERANKER_THEORY_AND_RESULTS.md#the-exponent-is-learned-to-be-about-2
[plot]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/plots/degree_exponent.png
[effexp]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L1301
[why2]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2018
[oversample]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2130
[perpath]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2327
[is2]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2410
[degleak]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2565
[leakprior]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2724
[baserate]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L2849

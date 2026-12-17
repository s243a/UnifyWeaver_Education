<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 2: Folder trees as circuits

**Status:** draft. The results are the sources' own numbers, at the commits pinned in the links.
The six-folder example in section 2.9 was worked out for this chapter, and its numbers can be
checked by hand or with a few lines of NumPy.

This chapter is about one idea: every re-ranker in the book spreads the student's weight over the
folder tree, and the useful ones do it the way current spreads through a resistor network. Once the
tree is a circuit, two questions come up that the rest of the book keeps returning to. Which
circuit? And, for a given circuit, what do you read off it: the **voltage** at each folder, or the
**current** that leaves the circuit there? Those are the two models of this chapter's title. They
solve the same equations and can still rank folders in completely different orders.

The chapter starts with the resistor analogy in general (2.1), then builds the folder-tree circuit
one piece at a time (2.2 to 2.8), then spends most of its length on the voltage model and the
current model (2.9 and 2.10), and ends with two decay ranges and the limits (2.11 and 2.12).

## 2.1 The resistor analogy in general

Two rules from statistics look exactly like circuit laws ([theory notes][resistor], section 1):

| Circuit | Statistics | What it answers |
| --- | --- | --- |
| Resistance `R` | Variance `v` | |
| Conductance `1/R` | Precision `1/v` | |
| Series: `R = R1 + R2` | `Var(X + Y) = vX + vY` | the uncertainty of a sum of independent inputs |
| Parallel: `1/R = 1/R1 + 1/R2` | `1/v = 1/v1 + 1/v2` | the uncertainty of several independent estimates of one target, combined |

The notes put it plainly: "It is an analogy of algebra, not of physics: variance is not measured in
ohms, and nothing flows." The two rules answer different questions. Combining estimates of the same
thing makes you more certain (parallel); adding up different uncertain things makes you less certain
(series). Probabilities of events, such as "all of these succeed", follow neither rule, though their
logarithms can.

Two more entries in the dictionary matter for this book ([theory notes][resistor], section 6):

- **An estimate is a voltage source.** Put estimate `x_i` behind a resistance equal to its variance
  `v_i` and join the sources at one node. Kirchhoff's current law gives the node voltage
  `V = Σ (x_i / v_i) / Σ (1 / v_i)`, which is the inverse-variance average, and the resistance seen
  from the node is the combined variance. This is Millman's theorem, and it is the static form of the
  Kalman update.
- **A voltage is a probability for a random walk.** In a network where a walker steps from `i` to a
  neighbour `j` with probability `c_ij / C_i` (`C_i` is the total conductance at `i`), hold one node
  at 1 volt and another at 0. The voltage at any node is then the probability that the walk from
  there reaches the 1-volt node first. The same linear system also gives the variance of a Gaussian
  field on the network: the resistance between two nodes. The notes check all of this on a small
  bridge circuit (edges a–c 1, a–d 2, c–d 1, c–b 2, d–b 1): `V_c = 2/5`, `V_d = 3/5`, effective
  conductance `7/5`, escape probability `7/15`, and `Var(X_a) = 5/7`.

The random-walk entry is the one to keep in mind. Section 2.9 uses it to say what the voltage model
and the current model each mean.

## 2.2 A re-ranker is a kernel on the tree

The student (chapter 4) gives each item a probability `q(f')` over folders. A re-ranker moves some of
that weight to nearby folders. Every fixed re-ranker in the book, and every weighted sum of them such
as the two-leak mix of section 2.11, is linear in `q` ([design note, "Theory"][design]):

    score(f) = Σ_f' q(f') · K(f | f')

`K(f | f')` says how much of the weight at folder `f'` is passed to folder `f`. The point of the
re-ranker is that the student is often close but wrong: about half of the items it misses at a list
of 120 have a top-10 pick within two hops of the right folder. Spreading weight along the tree lets
those near misses lift the folders around them.

Two families of `K` were tried: the hop kernel and the leaky network.

The combined model of chapter 4 is the exception. It adds the logs of the student's score, the hop
score and the network score, and then applies a softmax. A log followed by a softmax is not linear,
so that model is not a kernel in this sense, though each of its inputs is.

## 2.3 The hop kernel

The simplest kernel keeps a fixed share of weight per hop:

    K(f | f') ∝ r^hops(f, f'),      r = exp(-1/T)

normalised so that each source's weights sum to 1. `T` is a temperature; the re-ranker uses
`T = 0.5`, so `r ≈ 0.135` and about 86% of the weight is lost at each hop.

Written as a table, `K` is 6,174 × 6,174 for the sweep's tree. It does not need to be. On a tree,
two passes give the same sum exactly ([prototype README, "The hop kernel without an all-pairs
table"][twopass]):

- **Up** (leaves to root): `U(f) = w(f) + r · Σ_children U(c)`. This is the weight reaching `f`
  from inside its own subtree.
- **Down** (root to leaves): `D(root) = U(root)`, then `D(c) = U(c) + r · (D(parent) - r · U(c))`.
  The bracket is everything that reaches the parent except what came from `c`'s own subtree.

`D(f)` is then `Σ_x w(x) · r^hops(x, f)` for every folder at once. The re-ranker runs the passes
twice: once with `w = 1` to get each source's normaliser, and once with `w = q / normaliser` to get
the scores. On the real tree the two passes match the dense kernel to within 2e-16 to 8e-16 at five
temperatures, and run about as fast as multiplying by the dense kernel while needing only the parent
array. Chapter 5 shows these two passes written as Prolog goals.

## 2.4 The leaky network

The second family treats the tree as a circuit:

- each tree edge is a resistor with conductance `c` (one over its resistance);
- each folder has a second resistor, the **leak** or **shunt**, with conductance `g_f`, from the
  folder to ground;
- the student's weight `q(f)` is fed into each folder as a current.

Kirchhoff's current law at every folder (current in equals current out) gives one linear system for
the folder voltages `V`:

    (L(c) + G) V = q

`L(c)` is the tree's Laplacian weighted by the edge conductances, and `G` is the diagonal matrix of
leaks. In words: at folder `f`, the injected current `q(f)` leaves either along the edges, as
`c · (V_f - V_neighbour)` for each neighbour, or through the leak to ground, as `g_f · V_f`.

Every unit of current that goes in has to leave somewhere, and the only way out is through the
leaks. So the currents through the leaks add up to exactly 1, the total of `q`. That is why the
design note reads the score off the leaks:

    score(f) = g_f · V_f

"The score of a folder is the current that leaks out there, so the scores sum to 1 and nothing is
thrown away." The size of the leaks sets the range. A large leak drains the current near where it
went in, so the weight stays close to the student's picks. A small leak lets the current travel
before it drains, so the weight spreads further.

There is one more way to see the same system, which section 2.9 needs. The voltages `V` are the ones
that minimise

    E(V) = ½ Σ_edges c (V_i - V_j)²  +  ½ Σ_f g_f V_f²  -  Σ_f q(f) V_f

half the power dissipated in the resistors, less the power supplied by the current sources (an edge
dissipates `c (V_i - V_j)²` and a leak `g_f V_f²`). Setting the derivative to zero gives back
`(L + G) V = q`. So for a given network and a given `q` there is
exactly one voltage field. Nothing about how it is read changes it.

## 2.5 The per-hop factor

How much weight gets across one edge? On the network, the share that survives one hop into a folder
is close to ([design note][design]):

    factor ≈ c / (g + Σc)

where `Σc` is the total edge conductance at the folder entered. This is just Kirchhoff's law at that
folder: current arriving along one edge splits between the leak and the other edges in proportion to
their conductances. On the learned network the estimate reproduces the measured factors to a
root-mean-square log error of 0.06. Two things follow:

- With unit conductances the factor falls as `1 / (g + n)` for a folder with `n` neighbours, so a busy
  folder already passes less along each edge than a quiet one.
- On the learned network the leak is 60 to 89% of the denominator, so the factor is set mostly by the
  edge's own conductance, not by how many other edges share the folder.

The hop kernel has no such dependence: it keeps the same `r` per hop whatever the folder.

## 2.6 What adds along a path

Section 2.1 gave the series rule: resistances add, as variances do. That rule is about how uncertain
a difference is. What a re-ranker reads is something else: how far a voltage falls between the folder
where weight goes in and the folder being scored. On a leaky tree a different quantity adds along the
path, and this section says which one, when it reduces to adding resistances, and when to adding their
logarithms.

### Resistances add: the variance rule

With no leaks, the resistance between two folders on a tree is the sum of the edge resistances on the
path between them, since a tree has only one path. In the Gaussian-field reading of section 2.1, that
sum is the variance of the difference between the two folders' values. It says how uncertain the
difference is, not how much weight reaches the second folder.

### Attenuation adds: the voltage-divider rule

Feed current in at one folder `s` and follow the path to a folder `t`. Take one edge on that path,
from folder `u` to folder `v`, with resistance `R`. Let `F_v` be the resistance to ground of
everything on `v`'s side of that edge: `v`'s leak, in parallel with each of `v`'s other branches,
where each branch is its edge resistance in series with that branch's own `F`. On a tree the far side
is joined to the rest only through this one edge, so the edge and `F_v` form a voltage divider:

    V_v / V_u = F_v / (R + F_v)

Each `F` already includes everything beyond it, so the dividers along the path do not disturb one
another, and they multiply:

    V_t / V_s = ∏ over path edges  F / (R + F)

Taking logs turns the product into a sum. The quantity that adds is the edge's **attenuation**

    a = ln(1 + R / F)

which belongs to the edge together with its load, not to the edge alone. It is a voltage-divider
rule for successive stages, the way decibels add along a chain of amplifiers, not a resistance rule.
The `F` values come from the far end inward with the ordinary series and parallel rules, in one pass of
the same shape as the hop kernel's up pass (section 2.3). For a spread-out `q`, the voltages are a sum
of one such decay per source.

This rule is about voltage, which is a response, not a share of the weight. The share of a unit
current that leaves the circuit at `t` is the shunt current `g_t · V_t` (section 2.9), so in log
terms the current model adds one more term, `ln g_t`, at the folder being scored. With the same leak
everywhere that term is a constant and the two rankings agree; with different leaks they can differ.

This was checked for this chapter on a random tree of 40 folders, with edge resistances between 0.2
and 3 and leaks between 0.01 and 1: along a seven-hop path, the product of the divider fractions
matched the solved voltage to a relative error of 5e-16.

**Two readings of the same factor.** The fraction `F / (R + F)` is a probability whose odds are
`F : R`, so `R / F` is the odds against getting through and each attenuation is
`ln(1 + odds against)`. And since a voltage is a hitting probability (section 2.1), each factor is the
chance that a walk gets past the next edge, given that it got this far: on a tree the walk has to pass
every folder on the path. The factors are conditional probabilities, so this is the chain rule, and
their logs add like surprisals on the probability trees of the [theory notes][resistor] (section 6),
or like `r = -ln p` in their reliability series.

**When it is a resistance rule after all.** The attenuation has two limits:

- **Weak leak,** `R` much smaller than `F`: `a ≈ R / F`. Resistances add, each weighted by the
  admittance beyond it.
- **Strong leak,** `R` much larger than `F`: `a ≈ ln R - ln F`. The logarithms of the resistances
  add, plus one load term per folder.

The hop kernel at `T = 0.5` charges 2 nats per hop, so `R / F ≈ 6.4`: closer to the strong-leak
limit.

**How this fits sections 2.3, 2.5 and 2.7.** The per-hop factor of section 2.5, `c / (g + Σc)`, is
this exact factor with every branch beyond replaced by its own edge conductance, as if the folders
beyond it were grounded. A branch never conducts more than its first edge, so the estimate is never
above the exact factor; on the random tree above it ranged from 0.32 of the exact value up to equal.
The hop kernel charges every edge the same `1/T`. A real network charges `ln(1 + R / F)`, which is
larger where a big subtree hangs beyond the edge, because `F` is small there. Matching the hop kernel
means cancelling that difference, which is what the negative leaks of section 2.7, or the
`Z`-weighted edges of its passive version, do.

### The error of a solve is an excess energy

Section 2.4 wrote the network's voltages as the minimum of the energy `E(V) = ½ Vᵀ(L + G)V - qᵀV`.
For any other guess `V = V* + δ`, with `δ` its gap from the solution `V*`, expanding the quadratic gives

    E(V* + δ) = E(V*) + δᵀ((L + G)V* - q) + ½ δᵀ(L + G)δ

The middle term is zero because `(L + G)V* = q`, so the extra energy is exactly

    E(V) - E(V*) = ½ Σ_edges c (δ_i - δ_j)²  +  ½ Σ_f g_f δ_f²
 It is a sum of local terms, one pass over the edges and leaks, and needs no
eigenvectors. The conjugate-gradient solve of chapter 5 minimises exactly this quantity over its
search space at every step, so the error it drives down is the excess energy of its current guess.
That makes it a natural stopping rule, or a loss, that stays cheap at a million folders. Neither use
has been built.

There is a statistical-mechanics reading of this energy. Take two Gaussian distributions with the
same covariance `kT · (L + G)⁻¹` and means `δ` apart, where `kT` is a single number setting the size
of the random fluctuations (in physics, Boltzmann's constant times temperature). The Kullback-Leibler
(KL) divergence between them, a measure of how far apart two distributions are, is exactly the excess
energy divided by `kT`. That is a precise model for the analogy, the field you get by feeding
equal random currents in at every folder. It is an interpretation, not a result here. Nothing in the code samples the network, and
nobody has tested whether folder scores behave like such a field, so this book leaves it out.

## 2.7 The hop kernel as a network

The hop kernel can be written as a network. With unit edges, give a folder with `d` neighbours
the leak

    g(d) = (1 - r)(1/r - (d - 1))

and the solution for a current fed in at `s` is proportional to `r^hops(s, ·)` for every source `s`.
(Check it at a folder `h` hops from the source, with one neighbour at `h - 1` and `d - 1` at `h + 1`:
`d·r^h - r^(h-1) - (d-1)·r^(h+1) + g(d)·r^h = 0` reduces to the formula above.)

The catch is the sign. The leak is negative once `d > 1 + 1/r`. A negative leak would be a resistor
that feeds current in, which no passive circuit has. On the sweep's tree ([prototype README][twopass]),
a folder's degree has median 1, 90th percentile 4, 99th percentile 13, and maximum 167:

| Temperature | Kept per hop, `r` | Largest degree with a nonnegative leak | Folders above it | Exact-leak solve against `r^hops`, largest error |
| --- | --- | --- | --- | --- |
| 0.25 | 0.018 | 55 | 4 (0.1%) | 4e-17 |
| 0.35 | 0.057 | 18 | 32 (0.5%) | 2e-16 |
| 0.5 | 0.135 | 8 | 133 (2.2%) | 2e-16 |
| 0.7 | 0.240 | 5 | 304 (4.9%) | 1e-15 |
| 1.0 | 0.368 | 3 | 624 (10.1%) | 4e-15 |

At the re-ranker's temperature, 0.5, the leak is 6.389 at a folder with one neighbour, 0.336 at eight
neighbours, -0.528 at nine and -137.1 at the 167-neighbour folder. The identity still holds to
rounding error with the negative leaks; it is a linear system that solves, but not a passive resistor
network.

What the negative leak does is easy to see. A busy folder in this picture pumps current back in, so it
passes the full `r` along every one of its many edges. That is a hub broadcasting: the weight that
lands on it is sent out to all its neighbours, and it keeps very little.

### A passive version exists

The negative leaks belong to one picture only: unit edges, read as voltage. They do not mean that the
hop kernel lies outside passive circuits. A reviewer of this chapter gave an exact passive version for
any tree, read as collected current (the current model of section 2.9). Let

    Z_u = Σ_v r^hops(u, v)

be the hop kernel's normaliser at folder `u`, the same number the first of the two passes in section
2.3 computes. Then use

    leak:  g_u = Z_u
    edge:  c_uv = r · Z_u · Z_v / (1 - r²)

and read `g_u · V_u`. Every leak and every conductance is positive, and the collected currents are
exactly the normalised hop scores `Σ_f' q(f') · r^hops(f, f') / Z_f'`. The reviewer checked a star
with 12 leaves at `r = 1/2`: the unit-edge picture needs a leak of -4.5 at the centre, and the
weighted one is positive everywhere and exact. For this chapter it was also checked on the six-folder
tree of section 2.9 at `T = 0.5` and `T = 1` and on three random trees of 300 folders at `T = 0.5`.
The largest difference from the hop scores was 1.1e-16 in every case.

In this version the broadcasting shows up as edges instead of a negative leak. `Z` is large at a busy
folder and near it, and an edge's conductance grows with `Z` at both ends, so a hub's edges are very
good conductors.

So the precise statement is narrower than "the hop kernel is not a resistor network". It is not a
unit-edge network read as voltage, at any temperature where some folder has more than `1 + 1/r`
neighbours. And none of the edge and leak forms tuned in the experiments (unit or degree-based edges,
leaks uniform or growing with degree) has the weighted form above, so tuning those families could not
reach the hop kernel exactly.

## 2.8 Resistance from degree, and a semantic term

The fix that was proposed for broadcasting makes an edge's resistance grow with the degrees `n1` and
`n2` of its two ends ([design note, "Resistance from degree"][design]):

    R = sqrt((n1² + n2²) / E[n²])

and, with a term for how similar the two folders' descriptions are (a TF-IDF cosine `s`),

    c = ((n1² + n2²) / E[n²])^(-α/2) · (0.1 + s)^β

with `α = β = 1` for the fixed form and the conductances scaled to a mean of 1. Edges into a hub
become poor conductors, so current that reaches the hub tends to drain there instead of spreading.
Where the hop kernel keeps 3% of the weight on the 167-neighbour folder, this form keeps 36 to 80%.

When `α`, `β` and the leak were trained through the solve, they moved the same way in every run: `α`
to 2.0 to 2.2, `β` to about 0 (between -0.3 and +0.2), and the leak to 4 to 7 when fitted on items the
student had not seen. Training wants hubs penalised much harder than the square-root form, and has no
use for the description term. Chapter 3 is about what that exponent of about 2 does and does not mean.
Section 2.9 gives part of the answer: an exponent like that only means something together with the
way the circuit is read.

## 2.9 Two models: voltage and collected current

Section 2.4 read the score off the leaks, as current. That was a choice. The same solve gives two
numbers at every folder:

- the **voltage model** scores a folder by its voltage, `score(f) = V_f`;
- the **current model** scores a folder by the current that leaves the circuit there,
  `score(f) = g_f · V_f`.

Both come from the one voltage field of section 2.4. The question of which to read was raised in
review while the experiments were running, and it was tested directly ([prototype README, "Voltage
against collected current"][voltage]).

### When the two models agree

If every folder has the same leak `g`, the current model is the voltage model times a constant. The
two rank every folder in the same order, for every item. They can only differ when the leaks differ
from folder to folder, and every interesting network in this book has leaks that differ: leaks that
grow with degree, leaks set by item counts, and so on.

When the leaks differ, the current model is the voltage model with each folder multiplied by its own
leak. A folder with a big leak gets a boost under current that it does not get under voltage. Put the
other way round, the voltage model divides the current by the leak, and so it marks down exactly the
folders the current model favours.

### What each model means: a random walk

The random-walk entry from section 2.1 says what each reading is. Turn the circuit into a walk:

- the walker starts at folder `f` with probability `q(f)`;
- at each step at folder `f` it moves to neighbour `j` with probability `c_fj / (C_f + g_f)`, or it
  stops at `f` with probability `g_f / (C_f + g_f)`, where `C_f` is the total edge conductance at `f`.

Every walk stops somewhere, because every folder has a leak. Then, writing `N_f` for the expected
number of times the walker visits `f`:

    N_f = V_f · (C_f + g_f)          (expected visits)
    P(stops at f) = g_f · V_f        (collected current)

So the two models answer different questions about the same walk:

- **Current** is *where the walker ends up*. It is a probability distribution over folders, it sums
  to 1, and it is the natural answer to "which folder does this item belong in?"
- **Voltage** is *how often the walker passes through, per unit of exit*: visits divided by the total
  conductance at the folder. A busy folder is visited often, but it has many exits, so its voltage
  stays modest.

Both identities hold exactly. They were checked on the example below, for both a uniform leak and a
leak equal to the degree.

### A worked example

Take six folders: a root A with two children, B and C, and three leaves D, E and F under B.

```
            A  (2 neighbours)
          /   \
   (4) B         C (1)   <- student puts 0.4 here
     / | \
    D  E  F                <- student puts 0.6 on D
```

All edges have conductance 1. The student is fairly sure the item belongs in D (0.6) and gives the
rest to C (0.4). Here are the two models on two networks.

**Uniform leak, `g = 1` everywhere.** Voltage and current are the same numbers:

| Folder | A | B | C | D | E | F |
| --- | --- | --- | --- | --- | --- | --- |
| `V` = `g·V` | 0.129 | 0.123 | 0.265 | 0.361 | 0.061 | 0.061 |

Both models rank D, C, A, B, then E and F.

**Leak equal to the degree** (A 2, B 4, the others 1). Now the leaks differ, and so do the models:

| Folder | A | B | C | D | E | F |
| --- | --- | --- | --- | --- | --- | --- |
| Voltage `V` | 0.074 | 0.058 | 0.237 | 0.329 | 0.029 | 0.029 |
| Current `g·V` | 0.147 | 0.230 | 0.237 | 0.329 | 0.029 | 0.029 |

The voltage model ranks D, C, A, B. The current model ranks D, C, B, A: the busy folder B, whose leak
is 4, moves above A. In walk terms, a walker that starts at D steps up to B half the time, and B, with four
units of leak against four of edge, is where many walks stop. Under the voltage model B's many visits
are divided by its eight units of total conductance, and it falls back.

This is the whole effect in miniature. On the real tree, with 6,174 folders and many leaks that
differ, it changes almost every top-10 list.

### The two models on a network tuned for current

The first test froze each network as it had been tuned for the current model, and read both models
off the same solves. Test hit@10 / 50 / 120, in percent, and the length of list that catches the
right folder for 90% of items ("list"), five seeds per student; part of the source's table:

| Student | Network | Voltage | List | Current | List | Voltage minus current at hit@10 | Top-10 sets differ |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KL only | uniform leak | 70.1 / 86.9 / 92.6 | 92 | 70.1 / 86.9 / 92.6 | 92 | 0 | 0.0% |
| KL only | degree leak | 60.2 / 80.1 / 88.7 | 163 | 72.3 / 88.7 / 93.8 | 73 | -12.1 | 98.5% |
| KL only | item-count leak | 48.6 / 68.7 / 77.6 | over 512 | 72.5 / 87.8 / 93.3 | 81 | -23.9 | 99.8% |
| margin only | uniform leak | 82.6 / 92.9 / 95.5 | 34 | 82.6 / 92.9 / 95.5 | 34 | 0 | 0.0% |
| margin only | degree leak | 71.2 / 86.8 / 91.9 | 109 | 83.3 / 93.3 / 96.4 | 31 | -12.0 | 97.4% |
| margin only | item-count leak | 60.7 / 77.0 / 83.4 | 440 | 83.3 / 92.4 / 95.3 | 36 | -22.6 | 99.9% |

(The KL + margin student behaves the same: -12.4 and -23.3 points.)

- With equal leaks the two models give the same ranking on every item, as they must.
- With unequal leaks they are different rankings: the top-10 sets differ for 97 to 100% of items and
  share only 4 to 7 folders of 10.
- On a network tuned for current, the voltage model is far worse: 12 points of hit@10 on the degree
  leak and 23 to 24 on the item-count leak. It is worse than no re-ranker at all (70.3, 83.1 and 82.3
  for the three students). Dividing by the leak does not just remove the pull toward busy folders. It
  reverses it.

### The two models, each with its own network

The second test let each model choose its own network on held-out items, from the same grid: an edge
exponent `α`, a leak that grows with degree as `n^γ`, and the leak's size.

| Student | Model | Chosen network | Test hit@10 / 50 / 120 | List |
| --- | --- | --- | --- | --- |
| KL only | voltage | `α` 2, `γ` -1, leak 1 | 71.3 / 88.0 / 93.2 | 80 |
| KL only | current | `α` 0, `γ` 0.5, leak 1 | 72.3 / 88.7 / 93.8 | 73 |
| margin only | voltage | `α` 2, `γ` -1, leak 1 | 82.5 / 93.2 / 96.0 | 31 |
| margin only | current | `α` 0, `γ` 0.5, leak 1 | 83.3 / 93.3 / 96.4 | 31 |
| KL + margin | voltage | `α` 2, `γ` -1, leak 1 | 81.8 / 92.9 / 95.9 | 35 |
| KL + margin | current | `α` 0.6, `γ` 0.5, leak 1 | 82.2 / 93.2 / 96.1 | 34 |

- **Retuned, the voltage model nearly catches up.** It ends within 0.4 to 1.0 points of the current
  model at hit@10 and 0.1 to 0.7 at hit@50.
- **It gets there with the opposite network.** The current model picks leaks that grow with degree
  (`γ = 0.5`) and little or no edge penalty. The voltage model picks leaks that *shrink* with degree
  (`γ = -1`, so busy folders leak less and hold a higher voltage) and brings back a steep edge penalty
  (`α = 2`). Both of the voltage model's choices sit at the edge of their grids, so it may have a
  little more to give.
- **Where the leaks are fixed, it cannot.** In the item-count family the leaks follow the item count
  and only their overall size can change, so nothing can turn them upside down. The voltage model picks
  the weakest size it is offered and still ends 18 to 19 points behind at hit@10.
- The current model is ahead or level on every row.

### What this separates

The source draws three conclusions:

1. **What the circuit solves** is one voltage field per network.
2. **What the experiment rewards** depends on the model, and the tuned network is shaped by it. The
   same ranking quality is reached by two opposite networks: leaks growing with degree and no edge
   penalty, read as current; or leaks shrinking with degree and an edge penalty of 2, read as voltage.
   So a fitted leak exponent, or a fitted edge exponent, says nothing about the folder tree by itself.
   It is half of a pair with the model it was fitted under.
3. **The edge exponent of about 2 comes back** exactly when the reading cannot favour busy folders
   directly. That matches what the other exponent tests found (chapter 3).

The worked example shows why. The current model already contains a pull toward folders with big
leaks. The voltage model has to build that pull into the network instead, by giving busy folders
small leaks and starving their edges, so that current reaching them piles up rather than draining.

## 2.10 Items as leaves: why current is the natural model

There is a physical reason to prefer the current model, and it comes from asking what a leak is.

In the real data a folder holds items as well as subfolders. Draw each item as one more node hanging
off its folder by a single edge, and let every item node drain to ground: that is where an item's
answer ends up. A folder with `k` items then has `k` extra ways for current to leave, so its leak
should grow with `k`. The prototype used ([prototype README, "A leak from item counts"][itemleak]):

    leak(f) = λ · (1 + k_f) / mean(1 + k)

with unit edges and one free size `λ`.

On this model the current into a folder's items is exactly the thing the re-ranker is trying to
predict: which folder's items this new item belongs with. Voltage is not another reading of the same
answer. It is a different quantity, and the frozen test above agrees: on the item-count network the
voltage model is 23 to 24 points behind.

How well does it do as a re-ranker, read as current? At size 10, against a uniform leak, it gains
+2.4, +0.7 and +1.5 points of hit@10 for the KL-only, margin-only and KL + margin students. Against
the default (a uniform leak, then a pull toward busy folders of `n^0.25` on the scores) it gains +0.9
on the KL-only student and is level on the margin students at hit@10, with slightly longer lists.

One more result shows how the leak and the scores trade off. Using the item count directly as a
multiplier on the scores, with exponent 1, loses 13 to 14.5 points of hit@10; left free, the exponent
falls to 0.1 to 0.25. The count works at full strength inside the leak and fails at full strength on
the scores, because the circuit already damps it: the leak's size does the job a smaller exponent
would.

## 2.11 Two ranges

A single leak gives a single decay range. The miss rate against list size is not one exponential:
two ranges, of about 3 and 50 to 75 folders, fit it well ([design note][design]). So the re-ranker was
given two ([prototype README, "Two-leak mix"][twoleak]):

    score = (1 - w) · short + w · long

two solves on the same network, one with a large leak and one with a small one. Held-out selection
chose a mix for every student, always with `w = 0.5`. In the first run every chosen long leak was
0.03, the smallest value in the grid; the design note reports the mix with a short leak of 10 to 30
and a long leak of 0.003 to 0.01. On the two margin students the mix beats the single leak at every
list size, by 0.2 to 1.3 points, and beats the hop kernel at hit@10 (+1.5 and +1.0).

When the hop kernel and the network were offered together as features of one model (chapter 4), the
model kept both: the hop kernel for the short range, and the network, at the smallest leak offered,
for the long one.

## 2.12 What is shown here, and what is not

- **Shown:** with unit edges the hop kernel needs negative leaks at busy folders (exact to rounding
  error at five temperatures), while a weighted network with positive leaks and conductances, read as
  current, reproduces it exactly (checked on small and random trees, not on the sweep's tree); the two
  passes reproduce the dense hop kernel; on networks with unequal
  leaks, the voltage and current models give different rankings, and the current model is ahead or
  level everywhere. All on one tree: 6,174 folders and 21,283 WordNet noun items, five seeds per
  student.
- **Shown:** along a tree path, a single source's voltage is the product of voltage-divider
  fractions, so attenuations `ln(1 + R / F)` add (exact for any tree; checked on one random tree of
  40 folders); section 2.5's per-hop estimate is never above the exact factor. The excess energy of a
  guess is `½ Σ c (δ_i - δ_j)² + ½ Σ g δ²` (exact algebra).
- **Not tried:** the excess energy as a stopping rule or a loss, and the statistical-mechanics reading
  of section 2.6.
- **Not shown:** that any of the fitted exponents is a property of folder trees in general. Section
  2.9 is the reason for caution: each fitted number is tied to the model it was read under.
- **Not shown:** the voltage model's best network. Its search stopped at the edge of the grid.
- **Not tried here:** trees with more than one route between folders. The circuit view covers them,
  but the two passes of section 2.3 do not; chapter 5's conjugate-gradient solve does.

## Key results

| Result | Value |
| --- | --- |
| Hop kernel as a unit-edge network, read as voltage | leak `(1 - r)(1/r - (d - 1))`, negative above `d = 1 + 1/r`; 133 folders (2.2%) at `T = 0.5` |
| Hop kernel as a weighted network, read as current | leak `Z_u`, edge `r·Z_u·Z_v/(1 - r²)`, all positive, exact |
| Two passes against the dense hop kernel | within 2e-16 to 8e-16 |
| Per-hop factor estimate against the learned network | root-mean-square log error 0.06 |
| Leak's share of the denominator on the learned network | 60 to 89% |
| Divider product against the solved voltage, seven-hop path, random 40-folder tree | relative error 5e-16 |
| Section 2.5 estimate against the exact divider factor, same tree | 0.32 to 1.0 of the exact value, never above |
| Weight kept on the 167-neighbour folder | hop kernel 3%; degree form 36 to 80% |
| Voltage vs current, equal leaks | identical rankings |
| Voltage vs current, unequal leaks | top-10 sets differ on 97 to 100% of items |
| Voltage on a network tuned for current | 12 to 24 points of hit@10 lower |
| Voltage with its own network | within 0.4 to 1.0 points, with `γ = -1` and `α = 2` |
| Items as leaves vs uniform leak, hit@10 | +2.4, +0.7, +1.5 |
| Two-leak mix | `w = 0.5`; beats the hop kernel at hit@10 on margin students by 1.5 and 1.0 |

## Sources

- [Resistor analogy theory notes][resistor] (sections 1 and 6) and the [resistor workbook][workbook]
- [Re-ranker theory and results][design], "Theory" and "Results"
- Prototype README: [hop teacher against a leaky spread][hopleaky], [the hop kernel without an
  all-pairs table][twopass], [voltage against collected current][voltage], [a leak from item
  counts][itemleak], [two-leak mix][twoleak]
- [Leaky graph diffusion][leaky]: the general operator and its electrical and thermal construction
- [Kernel smoothing theory][kernel]: graph-Laplacian smoothing and Green's functions

Next: [Chapter 3: What a fitted exponent means](03_what_a_fitted_exponent_means.md).
Back: [Chapter 1](01_introduction.md) · [Book contents](README.md)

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

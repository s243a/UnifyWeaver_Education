<!--
SPDX-License-Identifier: MIT AND CC-BY-4.0
Copyright (c) 2026 UnifyWeaver Contributors

This documentation is dual-licensed under MIT and CC-BY-4.0.
-->

# Chapter 7: GPU cost and precision

**Status:** outline.

## Purpose

Answer the three practical questions about running these models on a small GPU: when does the GPU
pay for itself, how large a tree fits, and how much precision can be given up without losing hits.

## Sections

1. **A cost model for placement.** SWI cost linear in batch size and growing with the depth of the
   lowest common ancestor; JAX cost a fixed cost per call plus a per-pair cost; crossovers
   `B* = F_gpu / (c − g_gpu − h)` against SWI and `B* = (F_gpu − F_cpu) / (g_cpu − g_gpu)` against JAX
   on the CPU.
2. **Fitting it.** Constants fitted in-sample to the crossover benchmark on one machine; why the
   earlier predictions were off.
3. **What it means for placement.** GPU against SWI is decided by host code; GPU against JAX-CPU by
   row width and cache. A placement rule needs a margin because the crossover is a ratio of two
   small numbers.
4. **Memory at a million folders.** The tree kernel holds whole score vectors: items × folders ×
   bytes × about five live arrays. Four things that make it practical: 32-bit and chunks, implicit
   gradients instead of unrolling, sparse input with a local solve, returning the top N only.
5. **Depth and parallelism.** One scatter per tree level; a deep, narrow tree gives many small steps.
6. **Sixteen bits.** Storage and accumulation as separate variables; float32, float16, fp16 storage
   with fp32 compute, two mixed forms, bfloat16.
7. **The measure that matters.** Lost shortlist hits and the hit@k curve, not agreement with 64-bit
   logits.
8. **Training in less than 64 bits.** A short run on the CPU in 32-bit and mixed 16-bit, and where a
   training step's memory goes.
9. **What is still to measure.** The precision check on the trained checkpoint on the card; training
   end to end on the card; the training step's peak memory on the card; full-length reduced-precision
   training with several seeds.

## Key results, as the sources state them

Cost model (in-sample fit, GTX 1660 SUPER, i7-10700KF, WSL):

| Constant or result | Value |
| --- | --- |
| SWI per pair at the root, per level of LCA depth | 1.22 µs, 0.079 µs |
| GPU per pair (intercept) | 13.2 ns |
| Extra fixed cost the GPU pays back over JAX-CPU | 1.49 ms (IQR 1.11–1.92) |
| Host pack and decode per pair | 7.9 ns with NumPy; 1,114 ns with a Python loop |
| Crossover against SWI | every model value within about 1.5× of the measured bracket |
| Broom tree, depth 499 | GPU 26× on compute at 131k pairs |
| Shallow or small trees | no GPU win against JAX-CPU at any tested batch |

Memory plan for the tree kernel (32-bit, five arrays):

| Folders | Bytes per item | Items that fit in 6 GB, leaving a third free |
| --- | --- | --- |
| 6,174 | 0.12 MB | about 32,000 |
| 100,000 | 2 MB | about 2,000 |
| 1,000,000 | 20 MB | about 200 |

16-bit, the full pipeline (`filed`: student, softmax, default re-ranker), trained student, 512 real
test items, CPU, PyTorch:

| Precision | hit@1 | hit@10 | hit@50 | hit@120 | Hits lost at 10 / 50 |
| --- | --- | --- | --- | --- | --- |
| float64 | 35.7 | 80.5 | 92.0 | 95.7 | |
| float32 | 35.7 | 80.5 | 92.0 | 95.7 | 0 / 0 |
| fp16 storage, fp32 compute | 35.7 | 80.5 | 92.0 | 95.7 | 0 / 0 |
| float16 throughout | 35.5 (-0.2) | 80.5 | 92.0 | 95.5 (-0.2) | 0 / 0 |
| bfloat16 | 33.8 (-2.0) | 79.9 (-0.6) | 92.2 (+0.2) | 95.5 (-0.2) | 7 / 0 |

- On the measure that matters, fp16 costs nothing that 512 items can detect; bfloat16 is ruled out.
- No hit lost in 512 items bounds the loss rate below about 0.6% at 95% confidence, not at zero.
- Memory was not measured in these runs; in fp16 storage with fp32 compute the solve's working
  arrays stay 32-bit, so the peak may not halve.

16-bit on the card (GTX 1660 SUPER, code at `57aea2177`), random trees only, because the real-tree
fixture and a trained checkpoint were not on that machine. 512 items with random titles and an
untrained student, scored against float64 on the same card ([commit 02f687b][gpu16], [supplement
results][gpusupp]):

- **fp16 as lowered fails** on any tree with a folder of more than 255 neighbours: the conductance
  squares the degree, fp16 ends at 65504, and every folder comes out `NaN`. The random trees have a
  folder of 328 neighbours at 6,174 folders and over 50,000 at a million, so hit@10 fell to about 0 at
  every size tested.
- **With the network computed in 32-bit and cast to fp16** (an experiment, not applied to the code),
  fp16 loses at most 2 of 512 hits at 10 at 6,174, 100,000 and 1,000,000 folders.
- **fp16 storage with fp32 compute** loses no hits at any size.

Largest batch of the default re-ranker, with PyTorch held to 4,608 MiB so nothing could spill to
system memory (peaks 3.6 to 4.1 GB):

| Folders | float32 | fp16, network in 32-bit | fp16 storage, fp32 compute |
| --- | --- | --- | --- |
| 100,000 | 1,984 | 3,968 | 1,824 |
| 1,000,000 | 196 | 392 | 168 |
| 2,000,000 | 83 | 166 | 83 |
| 4,000,000 | 47 | 94 | 40 |

- fp16 with the network in 32-bit fits twice the float32 batch. fp16 storage with fp32 compute fits
  no more than float32, because the working arrays stay 32-bit.
- At a million folders, 196 items fit in float32 under a 4.5 GiB cap, close to the plan's "about 200"
  in 6 GB with a third left free.

Training in reduced precision, short run on the CPU: 10 epochs (660 steps of 256), real tree, 512
test items, scored in 64-bit from the trained weights ([prototype README][trainprec]):

| Backend | Trained in | hit@1 | hit@10 | hit@50 | List for 90% reliable | Final loss |
| --- | --- | --- | --- | --- | --- | --- |
| JAX | float64 | 45.3 | 79.3 | 89.1 | 89 | 2.304 |
| JAX | float32 | 44.1 | 80.1 | 89.6 | 86 | 2.309 |
| JAX | mixed fp16 | 43.9 | 80.1 | 89.1 | 90 | 2.323 |
| PyTorch | float64 | 45.3 | 79.3 | 89.1 | 89 | 2.304 |
| PyTorch | float32 | 43.9 | 79.9 | 89.1 | 87 | 2.301 |
| PyTorch | mixed fp16 | 43.9 | 80.3 | 89.5 | 91 | 2.298 |
| PyTorch | float64, another seed | 44.9 | 80.7 | 90.2 | 101 | 2.120 |

- All three train: no non-finite loss and no skipped step. JAX and PyTorch agree in 64-bit to every
  digit shown.
- 32-bit and mixed fp16 differ from 64-bit by up to 1.4 points, in both directions; a second 64-bit
  seed moves by up to 1.7. With one seed the precision differences cannot be told from ordinary
  run-to-run spread.
- The run found a bug: the margin loss's stand-in for minus infinity, -1e300, does not fit below
  64-bit. The runtime now keeps it finite in the array's own precision.

Where a training step's memory goes, accounted on the CPU (batch 256, real tree; named arrays only,
so the true peak is higher) ([prototype README][trainmem]): 159.8 MB in float64, 79.9 in float32 and
72.5 in mixed fp16. Mixed fp16 saves 9% over float32, not half, because most of the memory is
items × folders arrays in the loss, which stays 32-bit.

## Sources

- [GPU cost model][costmodel] on `main`, and the [crossover benchmark README][bench]
- Prototype README: [memory at a million folders][memory], [16-bit plan][plan16], [16-bit results reshaped][res16], [16-bit by hit@k][hitk]
- [Local grounded diffusion][local]: the bounded local solve for a million folders
- [GPU scale results][scalejson] (PyTorch) and [precision results][precjson] (CPU)

## To write

- The card's fp16 and memory-scaling runs are folded in above from their results files; their
  prose write-up in the prototype README was not yet in at `02f687b`.
- Keep the cost model's caveat in the text: one machine, in-sample, not a validated placement rule.

[costmodel]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/proposals/GPU_TREE_DISTANCE_COST_MODEL.md
[bench]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/benchmarks/jax_gpu_crossover/README.md
[memory]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L3788
[plan16]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4618
[res16]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4802
[hitk]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/README.md?plain=1#L4882
[local]: https://github.com/s243a/UnifyWeaver/blob/3c1036a2c2f9d699db5f0fc78adc0a917c779dae/docs/design/LOCAL_GROUNDED_DIFFUSION.md
[scalejson]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/results_prolog_gpu_scale_torch.json
[precjson]: https://github.com/s243a/UnifyWeaver/blob/57aea2177eb81dd3ed60412ab15e6b6049ab80c4/prototypes/embedding_student_sweep/results_prolog_precision_cpu.json
[gpu16]: https://github.com/s243a/UnifyWeaver/commit/02f687b80eba61d5648db48053dbb0e96a8b1598
[gpusupp]: https://github.com/s243a/UnifyWeaver/blob/02f687b80eba61d5648db48053dbb0e96a8b1598/prototypes/embedding_student_sweep/results_prolog_precision_gpu_supplement.json
[trainprec]: https://github.com/s243a/UnifyWeaver/blob/02f687b80eba61d5648db48053dbb0e96a8b1598/prototypes/embedding_student_sweep/README.md?plain=1#L5007
[trainmem]: https://github.com/s243a/UnifyWeaver/blob/02f687b80eba61d5648db48053dbb0e96a8b1598/prototypes/embedding_student_sweep/README.md?plain=1#L5135

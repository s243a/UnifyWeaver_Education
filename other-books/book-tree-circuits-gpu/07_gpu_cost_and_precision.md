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
8. **What is still to measure.** Peak memory by variant on the card; the precision check on the
   trained checkpoint on the card; training in 32-bit.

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

## Sources

- [GPU cost model][costmodel] on `main`, and the [crossover benchmark README][bench]
- Prototype README: [memory at a million folders][memory], [16-bit plan][plan16], [16-bit results reshaped][res16], [16-bit by hit@k][hitk]
- [Local grounded diffusion][local]: the bounded local solve for a million folders
- [GPU scale results][scalejson] (PyTorch) and [precision results][precjson] (CPU)

## To write

- Fold in the card's fp16 and memory-scaling runs once they are in the prototype README.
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

# Deep learning: autograd → PyTorch → transformers → JEPA

**Goal:** Understand neural networks from first principles (build autograd yourself), become fluent in PyTorch, understand transformers deeply, and be able to read current research such as JEPA.
**Status:** ⚪ not started · **Builds on:** [Linear algebra](../linear-algebra/README.md)

## Resources
- Andrej Karpathy, *Neural Networks: Zero to Hero* (YouTube + GitHub)
- PyTorch tutorials: https://docs.pytorch.org/tutorials/
- *Dive into Deep Learning* (d2l.ai), as an optional reference
- Papers: Vaswani et al. (2017), "Attention Is All You Need"; Jay Alammar, "The Illustrated Transformer"; Harvard NLP, "The Annotated Transformer"
- JEPA: LeCun (2022), "A Path Towards Autonomous Machine Intelligence"; I-JEPA (Assran et al., 2023); V-JEPA (Bardes et al., 2024); V-JEPA 2 (2025)
- Setup when starting: `uv add torch`. Ask Claude.

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**Part 1: Zero to Hero (build it yourself)**
- [ ] 1. micrograd: backprop and autograd from scratch
- [ ] 2. makemore 1: bigram language model
- [ ] 3. makemore 2: MLP
- [ ] 4. makemore 3: activations, gradients, BatchNorm
- [ ] 5. makemore 4: becoming a backprop ninja (manual backprop)
- [ ] 6. makemore 5: WaveNet
- [ ] 7. Let's build GPT from scratch
- [ ] 8. Let's build the GPT tokenizer
- [ ] 9. Let's reproduce GPT-2 (124M)

**Part 2: PyTorch fluency**
- [ ] Tensors, autograd, `nn.Module`, `DataLoader`, training loops
- [ ] Optimisers, schedulers, regularisation, initialisation
- [ ] CNNs (enough for vision-based JEPA papers)
- [ ] Debugging training: overfitting a single batch, loss curves, gradient checks

**Part 3: Transformers in depth**
- [ ] Attention, multi-head attention, positional encodings
- [ ] Encoder vs decoder; pre-training objectives
- [ ] Scaling, efficiency, modern variants (RoPE, GQA, MoE)

**Part 4: JEPA and self-supervised learning**
- [ ] Self-supervised learning landscape: contrastive vs generative vs joint-embedding
- [ ] LeCun's world-model position paper
- [ ] I-JEPA, then V-JEPA and V-JEPA 2
- [ ] Implement a tiny JEPA on a toy dataset

## Project idea
A small JEPA-style model trained on a toy image dataset, compared against a reconstruction-based baseline, with a write-up.

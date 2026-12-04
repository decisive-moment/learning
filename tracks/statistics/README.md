# Statistics, experimentation & causal inference

**Goal:** Sound statistical reasoning. Design and analyse experiments, and draw credible causal conclusions from **observational data**.
**Status:** 🟡 basics done · **Builds on:** —

## Resources
- Kohavi, Tang & Xu, *Trustworthy Online Controlled Experiments* (A/B testing)
- Nick Huntington-Klein, *The Effect*, free online: https://theeffectbook.net
- Scott Cunningham, *Causal Inference: The Mixtape*, free online: https://mixtape.scunning.com
- Hernán & Robins, *Causal Inference: What If*, free PDF (more formal)
- Language: R or Python, whichever fits. Both are set up.

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**A. Foundations** ([notebooks](notebooks/))
- [x] Scientific method; sampling (nb1, nb2)
- [x] Descriptive statistics (nb3)
- [x] Probability; distributions; CLT (nb4, nb5, Distributions in R)
- [x] Inference: estimation, confidence intervals, hypothesis tests (nb6, t-test notebook)
- [ ] Linear regression as a tool for inference (assumptions, interpretation, robust SEs)
- [ ] Bootstrap and permutation tests
- [ ] Multiple testing

**B. Experimentation**
- [ ] A/B test design: randomisation unit, metrics, the OEC
- [ ] Power and sample size; minimum detectable effect
- [ ] Trustworthiness checks: SRM, A/A tests, guardrail metrics
- [ ] Variance reduction (CUPED)
- [ ] Pitfalls: peeking and sequential testing, novelty effects, interference
- [ ] Heterogeneous treatment effects

**C. Causal inference from observational data**
- [ ] Potential outcomes framework
- [ ] Causal diagrams (DAGs); confounding, colliders, back doors
- [ ] Regression adjustment, matching, propensity scores and weighting
- [ ] Fixed effects and panel data
- [ ] Difference-in-differences (including modern staggered-adoption methods)
- [ ] Synthetic control
- [ ] Instrumental variables
- [ ] Regression discontinuity (→ close-election analysis in [data journalism](../data-journalism/README.md))
- [ ] Event studies
- [ ] Sensitivity analysis and the limits of identification

## Project idea
Take a public observational dataset and a causal question. Draw the DAG, choose and justify a design, estimate the effect, and write it up for a non-technical reader.

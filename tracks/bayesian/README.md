# Bayesian statistics & Stan

**Goal:** Think in Bayesian terms, understand the maths and computation, and build, check and interpret models in Stan.
**Status:** 🟡 earlier work exists · **Builds on:** [Statistics](../statistics/README.md)

## Resources
- Richard McElreath, *Statistical Rethinking*, 2nd ed., plus his free lecture series on YouTube. Start here.
- Gelman et al., *Bayesian Data Analysis*, 3rd ed. (BDA3), free PDF. For the maths.
- Stan User's Guide and Reference Manual: https://mc-stan.org/docs/
- Gelman et al. (2020), "Bayesian Workflow" (paper)
- Setup to do when starting: the `rethinking` R package and `cmdstanr`. Ask Claude.

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**Foundations**
- [x] Bayes' rule and conjugate updating ([Biased Coin](notebooks/Biased%20Coin/))
- [ ] Grid approximation, quadratic approximation, sampling from the posterior (Rethinking ch. 2–3)
- [ ] Linear models, priors, prior predictive checks (ch. 4)
- [ ] Multiple regression and causal thinking with DAGs (ch. 5–6)
- [ ] Overfitting, regularisation, information criteria and cross-validation (ch. 7)
- [ ] Interactions (ch. 8)

**Computation**
- [x] MCMC by hand and with packages: LaplacesDemon, mcmc ([Titanic Survival](notebooks/Titanic%20Survival/))
- [ ] Metropolis, Gibbs, Hamiltonian Monte Carlo: how and why (ch. 9 + BDA3 ch. 11–12)
- [ ] Diagnostics: R-hat, ESS, divergences, trace plots

**Models**
- [~] Logistic regression ([Titanic Survival](notebooks/Titanic%20Survival/), including Stan)
- [ ] GLMs: binomial, Poisson, and maximum entropy (ch. 10–11)
- [ ] Mixtures, ordered categories, zero-inflation (ch. 12)
- [ ] Multilevel / hierarchical models (ch. 13–14)
- [ ] Measurement error and missing data (ch. 15)
- [ ] Workflow: simulation-based calibration, posterior predictive checks, model comparison

**Stan**
- [ ] Modern Stan syntax, blocks, vectorisation
- [ ] Reparameterisation (non-centred), debugging divergences

## Warm-ups
Your Titanic scripts no longer run on current library versions:
- LaplacesDemon `Specs` error (3 scripts)
- `%>%` not found (MCMC script)
- Old Stan array syntax in `titanic_logistic.stan`

## Project idea
A hierarchical model on real data, for example Indian state-level election results (links to [data journalism](../data-journalism/README.md)). Take it through the full workflow: priors → fit → check → interpret.

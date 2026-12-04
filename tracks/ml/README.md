# Machine learning: ISLR → ESL

**Goal:** A solid grasp of classical statistical learning. ISLR for intuition and practice, then ESL for the theory.
**Status:** 🟡 started (decision trees) · **Builds on:** [Linear algebra](../linear-algebra/README.md), [Statistics](../statistics/README.md)

## Resources
- James, Witten, Hastie, Tibshirani & Taylor, *An Introduction to Statistical Learning with Applications in Python* (ISLP), free: https://www.statlearning.com. An R edition (ISLR2) exists too.
- Hastie, Tibshirani & Friedman, *The Elements of Statistical Learning* (ESL), free PDF
- Stanford's ISLR lecture videos (Hastie & Tibshirani)

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

**ISLP**
- [ ] Ch 2: Statistical learning: bias–variance, assessing model accuracy
- [ ] Ch 3: Linear regression
- [ ] Ch 4: Classification: logistic regression, LDA/QDA, naive Bayes, KNN
- [ ] Ch 5: Resampling: cross-validation, bootstrap
- [ ] Ch 6: Model selection and regularisation: ridge, lasso, PCR, PLS
- [ ] Ch 7: Beyond linearity: splines, GAMs
- [ ] Ch 8: Tree-based methods: trees, bagging, random forests, boosting (WIP: [Decision Tree notebooks](notebooks/))
- [ ] Ch 9: Support vector machines
- [ ] Ch 10: Deep learning (overlaps the [deep learning](../deep-learning/README.md) track)
- [ ] Ch 11: Survival analysis
- [ ] Ch 12: Unsupervised learning: PCA, clustering
- [ ] Ch 13: Multiple testing

**ESL (selected chapters, after ISLP)**
- [ ] Ch 2–3: Overview; linear methods for regression
- [ ] Ch 4: Linear methods for classification
- [ ] Ch 7: Model assessment and selection
- [ ] Ch 9–10: Additive models and trees; boosting
- [ ] Ch 15: Random forests
- [ ] Others as interest dictates

## How to work
For each method, implement a simple version yourself first, then compare it with scikit-learn.

## Project idea
An end-to-end modelling project on a dataset you care about (elections, markets…). Compare several methods with honest validation, and write up what you found.

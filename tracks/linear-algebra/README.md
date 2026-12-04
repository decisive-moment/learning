# Linear algebra

**Goal:** A working, geometric understanding of linear algebra, solid enough to read ML and deep learning maths without friction.
**Status:** ⚪ not started · **Builds on:** —

## Resources
- Gilbert Strang, *Introduction to Linear Algebra* (your copy; note the edition here: ___)
- MIT 18.06 lectures by Strang (OCW, Spring 2010): https://ocw.mit.edu/courses/18-06-linear-algebra-spring-2010/
- 3Blue1Brown, *Essence of Linear Algebra* (for intuition, watch alongside)
- Later: MIT 18.065, *Matrix Methods in Data Analysis, Signal Processing, and Machine Learning* (Strang), which bridges to ML

## Syllabus
`[ ]` to do · `[~]` already known · `[x]` done here

- [ ] Vectors, linear combinations, dot products, lengths
- [ ] Matrices as linear transformations; matrix multiplication
- [ ] Solving Ax = b: elimination, LU factorisation, inverses
- [ ] Vector spaces and subspaces; column space and nullspace
- [ ] Rank, independence, basis, dimension: the four fundamental subspaces
- [ ] Orthogonality, projections, least squares
- [ ] Orthonormal bases, Gram–Schmidt, QR
- [ ] Determinants
- [ ] Eigenvalues and eigenvectors; diagonalisation
- [ ] Symmetric and positive definite matrices
- [ ] Singular value decomposition (SVD)
- [ ] Applications: PCA, low-rank approximation, Markov matrices
- [ ] Linear transformations and change of basis

## How to work
Do the problem sets by hand, then check them in NumPy. Implement small things yourself, such as elimination, Gram–Schmidt, and power iteration for eigenvalues.

## Project idea
Implement PCA from scratch with your own SVD-based code, apply it to a real dataset, and write a short explainer of what the singular vectors mean.

# likelyr <img src="man/figures/logo.png" align="right" height="140"/>

> **Note:** this is the `rework` branch, a ground-up rewrite in progress. It does not run yet.
> The working legacy version is on `main` (tag `v0-legacy`).

**likelyr** is a modular R framework for computing **integrated likelihoods**
under a zero-score expectation (ZSE) parameterization for arbitrary statistical 
models and scalar parameters of interest.

It decouples the integrated log-likelihood workflow into reusable pieces:

- **model specifications**
- $\psi$ **specifications** (parameter of interest)
- $\Omega_{\hat{\psi}}$ **sampling** (for implicit ZSE nuisance parameter)
- **expected log-likelihood construction**
- **nuisance-constrained optimization**
- **branch maximization and expansion**
- **branch averaging via log-sum-exp** (Monte Carlo approximation)
- **simulation tools to compare integrated vs profile log-likelihood**

The goal is to make integrated likelihood inference accessible, extensible, and reproducible.

## Installation

```r
# Development version
devtools::install_github("TimRuel/likelyr")
```

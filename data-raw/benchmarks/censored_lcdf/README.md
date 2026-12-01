# Censored binomial likelihood benchmarks

Scripts behind the "Numerical Approximations" vignette and the PR #178 design
discussion. Run each from this directory (`Rscript <file>.R`); each compiles
its own small Stan model(s) with rstan.

| Script | What it measures |
|---|---|
| `bench.R` then `run_bench.R` | Gradient time of the censored likelihood: per-observation branching loop (`v1_loop.stan`) vs. split in Stan `transformed data` (`v2_stan_split.stan`) vs. split in R (`v3_r_split.stan`); `v0_vectorized_exact.stan` is a small-n-only reference. |
| `overhead.R` | R-side call overhead floor for `grad_log_prob()`, to interpret the timings. |
| `grad_edge.R` | Where Stan's `binomial_lcdf()` gradient becomes non-finite, by n, p and z. |
| `grad_incbeta.R` | Same, for the exact incomplete-beta form `log(inc_beta(n - y, y + 1, 1 - p))`. |
| `accuracy.R` | Error of the continuity-corrected normal approximation vs. the exact CDF (pure R). |
| `alts.R` | Error of alternative approximations (Camp-Paulson, Edgeworth, windowed log-sum-exp, logistic CC, Poisson, beta_lccdf) (pure R). |
| `alt_bench.R` | Stan cost and accuracy (value and gradient) of those alternatives on 200 large-n observations. |

Note: `grad_log_prob()` returns gradients on the unconstrained scale, so
compare them with finite differences taken on that same scale.

# Numerical Approximations in imuGAP

`imuGAP` fits its model with Hamiltonian Monte Carlo (HMC) in Stan. HMC
needs the log-likelihood **and its gradient** to be finite and accurate
everywhere the sampler might go. Where an exact calculation is
numerically unstable or too slow, `imuGAP` substitutes an approximation.
This vignette records each one: what is approximated, why, how accurate
it is, and what the alternatives are.

This document is a stub. It currently covers one approximation in
detail, censored binomial likelihoods at large sample sizes. Other
numerical choices that should eventually be documented here include:

- the closed-form continuous-time Markov chain transition probabilities,
  and the Taylor expansion used when two dose hazards nearly coincide
  (`exp_diff_div()` in
  `inst/stan/functions/unrolled_dose_static_lambda.stan`);
- the root-finding solvers (`solver` in
  [`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md))
  that keep each parent location’s coverage equal to the
  population-weighted average of its children.

## Censored binomial likelihoods at large sample sizes

### What is computed

A censored observation tells us that true coverage is on one side of the
observed value (see
[`?canonicalize_observations`](https://accidda.github.io/imuGAP/reference/canonicalize.md)).
With $`Y \sim \text{Binomial}(n, p)`$, where $`p`$ is the modeled
coverage and $`y`$ the observed number vaccinated, the likelihood
contributions are:

- **left-censored** (`censored = 0`, observation is an upper bound):
  $`\Pr(Y \le y) = F(y; n, p)`$;
- **right-censored** (`censored = 1`, observation is a lower bound):
  $`\Pr(Y \ge y) = F(n - y;\, n,\, 1 - p)`$, i.e. the same calculation
  applied to the number *not* vaccinated.

So both directions need the log binomial CDF, $`\log F(y; n, p)`$, and
its derivative with respect to $`p`$.

### The problem

Stan’s built-in `binomial_lcdf()` returns correct *values* at every
sample size we tested, but its *gradient* with respect to $`p`$ becomes
`NaN` for large $`n`$. Single-observation tests (rstan 2.32, StanHeaders
2.39), with $`y`$ placed between −6 and +4 standard deviations from the
mean, gave:

| $`n`$         | gradient finite                                     |
|---------------|-----------------------------------------------------|
| ≤ 2,000       | all cases                                           |
| 2,500 – 5,000 | some cases (depends on $`p`$ and where $`y`$ falls) |
| ≥ 20,000      | none                                                |

A `NaN` gradient stops the sampler. Kindergarten and survey counts are
often in the thousands at county or state level, so this matters in
practice.

Rewriting the CDF exactly as a regularized incomplete beta function,
$`F(y; n, p) = I_{1-p}(n - y,\, y + 1)`$, via `inc_beta()` or
`beta_lcdf()`, does not help: it fails in exactly the same cases,
because it uses the same incomplete-beta gradient code inside Stan.

### What imuGAP does

Each censored observation is assigned to one of three groups, once, in
`transformed data` (`inst/stan/transformed_data/censored_split.stan`):

1.  **Exact**, $`n \le 1500`$: the exact, vectorized `binomial_lcdf()`.
2.  **Approximate**, $`n > 1500`$: the Camp–Paulson cube-root
    approximation, evaluated by `binomial_lcdf_camp_paulson_precomp()`
    from data-only coefficients precomputed once in `transformed data`
    (`camp_paulson_precomp()`):
    ``` math
    a_0 = \frac{1}{9(n - y)}, \quad a_1 = 1 - a_0, \quad
    b = \frac{1}{9(y + 1)}, \quad c = \left(\frac{y + 1}{n - y}\right)^{1/3},
    ```
    ``` math
    c_1 = (1 - b)c, \quad c_2 = bc^2, \quad u = \left(\frac{1 - p}{p}\right)^{1/3},
    ```
    ``` math
    \log F(y; n, p) \approx \log \Phi\!\left(\frac{c_1 u - a_1}{\sqrt{c_2 u^2 + a_0}}\right),
    ```
    evaluated with `std_normal_lcdf()`.
3.  **Uninformative**, $`y \ge n`$: $`F = 1`$ for every $`p`$, so the
    observation contributes nothing and is dropped. For example, an
    upper bound of 100% coverage.

The cutoff is set by `binomial_lcdf_exact_max()` in
`inst/stan/functions/observation_likelihood_reduce.stan`. It sits below
the smallest $`n`$ where gradient failures appeared. The same split is
applied to the pointwise log-likelihoods used for PSIS-LOO and WAIC
(`binomial_lcdf_stable()`), so model fitting and model comparison agree.

The split is done once, as data, rather than with an `if` inside a loop
over observations, so each group is evaluated with a single vectorized
call. In benchmarks of the likelihood term alone, this was about 12–21%
faster than a per-observation branching loop, with identical results (to
within about $`10^{-10}`$). It was also as fast as splitting the
observations in R before they reach Stan.

### How accurate is the approximation?

Absolute error in the log-likelihood,
$`|\log F_\text{approx} - \log F_\text{exact}|`$, for a single
observation just above the cutoff and at larger $`n`$. Columns are where
the observed count sits relative to the model’s mean, in standard
deviations: $`z = (y - np) / \sqrt{np(1-p)}`$.

|     n |    p |  z = -3 |  z = -2 |  z = -1 |   z = 0 |   z = 1 |   z = 2 |
|------:|-----:|--------:|--------:|--------:|--------:|--------:|--------:|
|  1501 | 0.90 | 0.00220 | 2.4e-04 | 1.4e-04 | 1.2e-05 | 3.0e-05 | 5.7e-06 |
|  1501 | 0.97 | 0.00680 | 9.4e-04 | 5.2e-04 | 9.1e-05 | 1.2e-04 | 2.3e-05 |
|  5000 | 0.90 | 0.00077 | 7.1e-05 | 4.4e-05 | 5.0e-07 | 8.8e-06 | 1.6e-06 |
|  5000 | 0.97 | 0.00280 | 2.9e-04 | 1.7e-04 | 3.2e-06 | 3.4e-05 | 6.8e-06 |
| 20000 | 0.90 | 0.00021 | 1.7e-05 | 1.1e-05 | 1.0e-07 | 2.2e-06 | 4.0e-07 |
| 20000 | 0.97 | 0.00076 | 7.0e-05 | 4.3e-05 | 4.0e-07 | 8.4e-06 | 1.6e-06 |

How to read this:

- **Near and above the mean** ($`z \ge -1`$) the error is small, around
  $`10^{-4}`$ or less. A left-censored observation is an upper bound, so
  the model’s coverage usually sits at or below it ($`z \ge 0`$).
- **In the lower tail at high coverage** ($`z = -3`$, $`p = 0.97`$,
  $`n = 1501`$), the error stays below $`7 \times 10^{-3}`$ (compared to
  about 0.5 for a continuity-corrected normal).
- **Accuracy improves with $`n`$**, and across 200 large-$`n`$
  observations in a Stan benchmark, the total log-likelihood error was
  about $`2.8 \times 10^{-3}`$ and the gradient error about $`0.01\%`$
  (relative norm).

### Limitations

- **Model comparison.** Pointwise log-likelihoods for large-$`n`$
  censored observations are approximate, so PSIS-LOO or WAIC differences
  that hinge on those observations inherit the small approximation
  error.
- **A fixed cutoff.** The safe cutoff depends on $`p`$ and on where
  $`y`$ falls, not only on $`n`$. The fixed value of 1500 is
  conservative, so some observations that could be evaluated exactly are
  approximated.

### Alternatives

Error columns: the largest absolute log-likelihood error over $`n \in`$
{1501, 5000, 20000}, $`p \in`$ {0.90, 0.97}, computed in R against the
exact CDF. Cost: time per gradient on the large-$`n`$ group relative to
the current method, from a Stan benchmark with 200 large-$`n`$
observations.

| method | error, z in -1..3 | error, z = -3 | error, z = -4 | relative cost |
|:---|:---|:---|:---|:---|
| Camp-Paulson (current) | 5.2e-04 | 6.8e-03 | 2.3e-02 | 1.5x |
| Normal (continuity-corrected) | 2.0e-02 | 4.8e-01 | 1.2e+00 | 1x |
| Edgeworth (skew-corrected) | 1.1e-03 | 2.2e-02 | 2.6e-01 | ~1.5x |
| Windowed log-sum-exp | 4.3e-15 | 8.9e-15 | 1.2e-14 | ~105x |

- **Camp–Paulson (current).** A cube-root transform of the beta form of
  the CDF, followed by one `std_normal_lcdf()`. With data-only terms
  precomputed in `transformed data` for both methods, it costs about
  1.5× per gradient relative to the normal approximation on the
  large-$`n`$ group and is roughly 20–600× more accurate, including in
  the lower tail.
- **Normal (continuity-corrected).** Slightly faster (1× vs. 1.5× on the
  large-$`n`$ group), but suffers from tail bias when $`p`$ is near 1.
- **Edgeworth (skewness-corrected normal).** Better near the mean, but
  still poor in the far tail, and the corrected CDF can become
  non-positive, so its log is undefined. Not recommended.
- **Windowed log-sum-exp.** Sum the exact pmf over a window below $`y`$:
  $`\log F \approx \log \sum_{k = y - w}^{y} \Pr(Y = k)`$. Accurate to
  machine precision, with stable gradients, but it needs hundreds of pmf
  evaluations per observation, about 100× slower even after precomputing
  $`\log \binom{n}{k}`$. Stan also can’t size the window from
  parameters, so it has to be wide enough from the data alone.
- **Raising the cutoff.** Little room: gradient failures start between
  $`n = 2000`$ and $`2500`$.
- **Exact value with an analytic gradient.** The derivative has a simple
  closed form, $`\partial F / \partial p = -n \Pr(Y' = y)`$ with
  $`Y' \sim \text{Binomial}(n - 1, p)`$. Stan’s language can’t attach a
  hand-written gradient to a function, though. Doing it would need a C++
  extension (more build complexity, especially on Windows) or a fix in
  Stan Math itself.

### Reproducing these results

The benchmark scripts (Stan models comparing implementations, the
gradient tests, and the alternative approximations) are in
`data-raw/benchmarks/censored_lcdf/`. The accuracy tables above are
computed when this vignette is built.

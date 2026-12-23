# Numerical Methods and Approximations in imuGAP

`imuGAP` fits a Bayesian hierarchical model with Hamiltonian Monte Carlo
(HMC) in Stan. We cover the theoretical conception of these models and
associated fitting processes in the other vignettes. That relative
simple theoretical approach, however, entails several detailed numerical
complexities. We document those numerical details here, in two sections:

1.  **Hierarchical aggregation consistency**: Because `imuGAP` aims to
    use multi-scale data, the various layers need to make consistent
    estimates. That requirement implies `imuGAP` must address the
    nonlinear link-scale averaging mismatch. We accomplish that with an
    correction offset for each parent location; that offset gets
    calculated using initial guesses followed by root-finding.
2.  **Censored binomial likelihoods at large sample sizes**: Because
    `imuGAP` supports censored observations, this means using
    `binomial_lcdf()`. However, the Stan implementation for
    `binomial_lcdf()` has gradient issues for some regions which are
    relevant to `imuGAP` use cases. For those regions, we switch to a
    Camp–Paulson cube-root approximation ([Camp 1951](#ref-camp1951);
    [Paulson 1942](#ref-paulson1942)).

(A third smaller numerical guard, `exp_diff_div()` in
`inst/stan/functions/unrolled_dose_static_lambda.stan`, uses a Taylor
series when two dose hazard rates nearly coincide so the continuous-time
Markov chain transition probabilities avoid $`0/0`$ cancellation.)

------------------------------------------------------------------------

### 1. Hierarchical Aggregation Consistency

#### The aggregation problem

`imuGAP` models uptake propensity on a link scale, starting from the
enclosing root population with $`\eta_{0, c} = g(p_{0, c})`$ (for
$`g(\dots)`$`logit` or `probit`), then adds zero-centered child spatial
offsets $`\delta_k`$ ($`\sum_{k=1}^K w_k \delta_k = 0`$) for each parent
node in the location tree, where $`w_k`$ are normalized child population
fractions of the parent ($`\sum_{k=1}^K w_k = 1`$).

Because the inverse link $`g^{-1}`$ is nonlinear, setting child link
scale propensity to $`\eta_{k, c} = \eta_{0, c} + \delta_k`$ introduces
Jensen’s inequality bias:

``` math
\sum_{k=1}^K w_k\, g^{-1}(\eta_{0, c} + \delta_k) \neq p_{0, c}.
```

To enforce exact population-weighted aggregation consistency at every
parent node and cohort, `imuGAP` introduces a per-parent, per-cohort
shift $`\mu_c`$ (`accumulate_hierarchical_raw_phi()` in
`inst/stan/functions/layer_offsets_dispatch.stan`) so that child
$`\eta_{k, c} = \eta_{0, c} + \mu_c + \delta_k`$ satisfy

``` math
f(\mu_c) = \sum_{k=1}^K w_k\, g^{-1}(\eta_{0, c} + \mu_c + \delta_k) - p_{0, c} = 0.
```

Solving this inside HMC presents two numerical constraints:

- **Autodiff cost**: unrolling a solver in Stan records every iteration
  on the autodiff tape, so the solver must reach target precision
  (e.g. $`|f(\mu_c)| < 10^{-12}`$ for machine precision, the default) in
  as few steps as possible.
- **Smoothness and stability**: $`f'(\mu_c)`$ for probabilities near
  limits ($`p_{0, c}`$ near $`0`$ or $`1`$) or with highly variable,
  large spatial offsets $`\delta_k`$ can lead solvers to overshoot and
  thus require step guards. However, HMC also needs functions which are
  smooth and differentiable.

`imuGAP` splits this task into two configurable stages in
[`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md):
an analytical initial guess (`guesser`) followed by a safeguarded
root-finder (`solver`).

#### Initial guesses (`guesser`)

A useful initial guess $`\mu_c^{(0)}`$ places the solver close to the
root before any iterative steps run, reducing both iteration count and
autodiff tape size. You can select a guesser via
`imugap_options(guesser = ...)`; with the default `guesser = "auto"`,
`imuGAP` uses `"taylor2"` for `link = "logit"` and `"pade"` for
`link = "probit"`.

The available initializers in `inst/stan/functions/guess/` compute
$`\mu_c^{(0)}`$ from the weighted central moments of the child offsets,
$`m_r = \sum_{k=1}^K w_k \delta_k^r`$:

- `"zero"` (`zero.stan`): sets $`\mu_c^{(0)} = 0`$, which is primarily
  used for benchmarking diagnostics.
- `"taylor2"` (`taylor2_logit.stan`, `taylor_logit.stan`,
  `taylor_probit.stan`): 2nd-order moment expansion in $`m_2`$. For the
  logit link, $`\mu_c^{(0)} = \frac{1}{2} m_2 (2 p_{0, c} - 1)`$.
- `"taylor4"` (`taylor_logit.stan`, `taylor_probit.stan`): extends the
  moment expansion through $`m_3`$ and $`m_4`$ to capture skewness and
  kurtosis in child offsets.
- `"pade"` (`pade.stan`, `pade_probit.stan`): constructs a Padé
  $`[1/1]`$ rational approximant from the 2nd-, 3rd-, and 4th-order
  series terms ($`c_1, c_2, c_3`$), falling back to $`c_1 + c_2 + c_3`$
  when the denominator $`c_1 - c_3`$ is ill-conditioned
  ($`c_3 / c_1 \ge 0.6`$ or sign flip).
- `"asymptotic"` (`asymptotic.stan`) and `"conditioned"`
  (`conditioned_logit.stan`, `conditioned_probit.stan`): specialized
  approximations targeting large-offset and tail regimes.

#### Root-finding solvers (`solver`)

Starting from $`\mu_c^{(0)}`$, `imuGAP` refines $`\mu_c`$ using one of
the solvers in `inst/stan/functions/solvers/`, configured via
`imugap_options(solver = ...)`:

- **Halley’s method** (`"halley2"`, default, and `"halley10"`,
  implemented in `halley.stan`): uses $`f`$, $`f'`$, and $`f''`$ for
  cubic convergence, running up to 2 steps (`"halley2"`) or 10 steps
  (`"halley10"`) and exiting early once $`|f(\mu_c)| < 10^{-12}`$ or
  $`f'(\mu_c) \le 10^{-12}`$. To prevent wild steps without introducing
  non-smooth branches, `halley.stan` applies smooth algebraic damping to
  both the Halley curvature term $`\kappa = \frac{1}{2} f f'' / (f')^2`$
  and the raw step:

  ``` math
  \tilde{\kappa} = \frac{\kappa}{\sqrt{1 + (\kappa / 0.8)^2}}, \qquad
  \Delta\mu = \frac{\text{raw\_step}}{\sqrt{1 + (\text{raw\_step} / M)^2}},
  ```

  where $`M = \max(10^{-8}, \max_k |\delta_k|)`$.

- **Newton-Raphson** (`"newton2"`, implemented in `newton.stan`):
  2nd-order method using $`f`$ and $`f'`$ with the same smooth step
  bound $`M`$.

- **Stan built-in algebra solver** (`"builtin"`, implemented in
  `builtin_rootfinding.stan`): wraps Stan’s `algebra_solver()`, which
  computes implicit-function gradients directly instead of unrolling
  iterations, at higher per-call overhead.

- **Direct (experimental/benchmark-only)** (`"direct"`, implemented in
  `direct.stan` / `dispatch.stan`): uses the raw `guesser` shift
  directly without iterative root-finding (`0` steps). Intended only for
  benchmarking guesser accuracy; piecewise-defined guessers (such as
  `"pade"` and `"conditioned"`) expose non-smooth regime switches
  directly to HMC under `"direct"`.

#### Why aggregation consistency matters in practice

To see the effect of enforcing
$`\sum_{k=1}^K w_k p_k = p_{\text{parent}}`$, you can compare the
pre-fitted 2-layer model `fit_sim_2layer` (which uses the default
`"halley2"` solver) against an unaggregated fit on the exact same
2-layer inputs using
`imugap_options(guesser = "zero", solver = "direct")` ($`\mu_c = 0`$).
Both models share the same data and likelihood, differing only in
whether the hierarchical aggregation shift $`\mu_c`$ is solved. (The
unaggregated comparison fit runs with `chains = 2L, iter = 500L` to keep
vignette build times modest.)

    #> 
    #>  Elapsed Time: 0.004 seconds (Generated Quantities)
    #> 
    #>  Elapsed Time: 0.002 seconds (Generated Quantities)

The following plot shows the posterior distribution (median with 50% and
95% credible intervals across MCMC draws) of the top-level $`\phi`$
residuals by cohort, $`\phi_{\text{State}} - \hat{\phi}_{\text{root}}`$
(`state - state_estimated`), without child deltas.

![Top-level cohort baseline residuals (true state trend minus estimated
root propensity) across MCMC draws with (halley2) and without (direct,
zero) hierarchical aggregation consistency. Lines show posterior
medians; shaded bands show 50% and 95% credible
intervals.](numerical_approximations_files/figure-html/phi-root-error-plot-1.png)

Top-level cohort baseline residuals (true state trend minus estimated
root propensity) across MCMC draws with (halley2) and without (direct,
zero) hierarchical aggregation consistency. Lines show posterior
medians; shaded bands show 50% and 95% credible intervals.

The next plot compares the signed parent-vs-weighted-child discrepancy
$`p_{\text{State}} - \sum_{k=1}^K w_k p_k`$ across ages 2–18 for each
dose (posterior median and 95% credible interval). With `"halley2"`, the
parent prediction matches the population-weighted child average to
within numerical precision, whereas skipping the aggregation shift
leaves a systematic Jensen’s inequality gap.

![Parent-level vs. population-weighted child coverage discrepancy
(posterior median and 95% credible interval) with (halley2) and without
(direct, zero) hierarchical aggregation
consistency.](numerical_approximations_files/figure-html/agg-comparison-plot-1.png)

Parent-level vs. population-weighted child coverage discrepancy
(posterior median and 95% credible interval) with (halley2) and without
(direct, zero) hierarchical aggregation consistency.

------------------------------------------------------------------------

### 2. Censored Binomial Likelihoods at Large Sample Sizes

HMC uses both the log-posterior and its gradient for each leapfrog step.
To be most effective, calculations therefore must remain finite, smooth,
and fast across the entire parameter space. Our use cases for `imuGAP`
include relatively large sample sizes (e.g. state-wide surveys) for near
1 probabilities (e.g. measles vaccination coverage targets
$`\ge 95\%`$). We also support censored observations.

#### What is computed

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

#### The problem

Stan’s built-in `binomial_lcdf()` returns correct *values* at every
sample size we tested, but its *gradient* with respect to $`p`$ becomes
`NaN` for large $`n`$. Single-observation tests (rstan 2.32, StanHeaders
2.39), with $`y`$ placed between -6 and +4 standard deviations from the
mean, gave:

| $`n`$          | gradient finite                                     |
|----------------|-----------------------------------------------------|
| $`\le`$ 2,000  | all cases                                           |
| 2,500 – 5,000  | some cases (depends on $`p`$ and where $`y`$ falls) |
| $`\ge`$ 20,000 | none                                                |

A `NaN` gradient stops the sampler. Kindergarten and survey counts are
often in the thousands at county or state level, so this matters in
practice.

Rewriting the CDF exactly as a regularized incomplete beta function,
$`F(y; n, p) = I_{1-p}(n - y,\, y + 1)`$, via `inc_beta()` or
`beta_lcdf()`, does not help: it fails in exactly the same cases,
because it uses the same incomplete-beta gradient code inside Stan.

#### What imuGAP does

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

#### How accurate is the approximation?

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

#### Limitations

- **Model comparison.** Pointwise log-likelihoods for large-$`n`$
  censored observations are approximate, so PSIS-LOO or WAIC differences
  that hinge on those observations inherit the small approximation
  error.
- **A fixed cutoff.** The safe cutoff depends on $`p`$ and on where
  $`y`$ falls, not only on $`n`$. The fixed value of 1500 is
  conservative, so some observations that could be evaluated exactly are
  approximated.

#### Alternatives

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
  1.5$`\times`$ per gradient relative to the normal approximation on the
  large-$`n`$ group and is roughly 20–600$`\times`$ more accurate,
  including in the lower tail.
- **Normal (continuity-corrected).** Slightly faster (1$`\times`$
  vs. 1.5$`\times`$ on the large-$`n`$ group), but suffers from tail
  bias when $`p`$ is near 1.
- **Edgeworth (skewness-corrected normal).** Better near the mean, but
  still poor in the far tail, and the corrected CDF can become
  non-positive, so its log is undefined. Not recommended.
- **Windowed log-sum-exp.** Sum the exact pmf over a window below $`y`$:
  $`\log F \approx \log \sum_{k = y - w}^{y} \Pr(Y = k)`$. Accurate to
  machine precision, with stable gradients, but it needs hundreds of pmf
  evaluations per observation, about 100$`\times`$ slower even after
  precomputing $`\log \binom{n}{k}`$. Stan also can’t size the window
  from parameters, so it has to be wide enough from the data alone.
- **Raising the cutoff.** Little room: gradient failures start between
  $`n = 2000`$ and $`2500`$.
- **Exact value with an analytic gradient.** The derivative has a simple
  closed form, $`\partial F / \partial p = -n \Pr(Y' = y)`$ with
  $`Y' \sim \text{Binomial}(n - 1, p)`$. Stan’s language can’t attach a
  hand-written gradient to a function, though. Doing it would need a C++
  extension (more build complexity, especially on Windows) or a fix in
  Stan Math itself.

#### Reproducing these results

The benchmark scripts (Stan models comparing implementations, the
gradient tests, and the alternative approximations) are in
`data-raw/benchmarks/censored_lcdf/`. The accuracy tables above are
computed when this vignette is built.

------------------------------------------------------------------------

## References

Camp, Burton H. 1951. “Approximation to the Point Binomial.” *The Annals
of Mathematical Statistics* 22 (1): 130–31.
<https://doi.org/10.1214/aoms/1177729705>.

Paulson, Edward. 1942. “An Approximate Normalization of the Analysis of
Variance Distribution.” *The Annals of Mathematical Statistics* 13 (2):
233–35. <https://doi.org/10.1214/aoms/1177731608>.

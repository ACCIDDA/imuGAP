/**
 * @file observation_likelihood_reduce.stan
 * @brief Per-iteration (model) observation likelihood kernels and reduce_sum callbacks.
 *
 * Implements vectorized non-exact / endpoint evaluators and typed partial sum
 * callbacks compatible with Stan's `reduce_sum` for unmixed and mixed
 * observation streams across uncensored, right-censored, and left-censored
 * likelihoods.
 */

/**
 * Clamp probability vector into (1e-12, 1 - 1e-12) for numerical stability.
 */
vector clamp_probs(vector p) {
  return fmin(1.0 - 1e-12, fmax(1e-12, p));
}

/**
 * Camp-Paulson cube-root approximation to log P(Y <= y), Y ~ Binomial(n, p),
 * summed over observations using coefficients from `camp_paulson_precomp()`.
 *
 * Used for large `n`, where the exact `binomial_lcdf` gradient is unstable.
 */
real binomial_lcdf_camp_paulson_precomp(matrix coeffs, vector p) {
  int len = size(p);
  vector[len] pc = clamp_probs(p);
  vector[len] u = cbrt((1.0 - pc) ./ pc);
  return std_normal_lcdf(
    (coeffs[, 3] .* u - coeffs[, 2]) ./ sqrt(coeffs[, 4] .* square(u) + coeffs[, 1])
  );
}

/**
 * Exact log P(Y <= 0 | n, p) = n * log1m(p), summed over observations.
 */
real binomial_lcdf_y0(vector nv, vector p) {
  return dot_product(nv, log1m(clamp_probs(p)));
}

/**
 * Exact log P(Y <= n - 1 | n, p) = log1m_exp(n * log(p)), summed over
 * observations.
 */
real binomial_lcdf_ynm1(vector nv, vector p) {
  return sum(log1m_exp(nv .* log(clamp_probs(p))));
}

/**
 * Mixture probability for each observation in `idx`, from flattened weighted
 * stratum probabilities and per-observation [start, end] bounds.
 *
 * When `complement` is non-zero, returns `1.0 - p` (for right-censored streams).
 */
vector mixture_probs(array[] int idx, array[,] int obs_map, vector weighted, int complement) {
  vector[size(idx)] p;
  for (k in 1:size(idx)) {
    int st = obs_map[1, idx[k]];
    int en = obs_map[2, idx[k]];
    p[k] = sum(segment(weighted, st, en - st + 1));
  }
  return complement ? 1.0 - p : p;
}

/**
 * Partial log-likelihood for unmixed uncensored observations (unnormalized).
 */
real unmixed_uncensored_partial_lpmf(
  array[] int y_obs_slice,
  int start,
  int end,
  array[] int y_smp,
  vector p
) {
  return binomial_lupmf(y_obs_slice | y_smp[start:end], p[start:end]);
}

/**
 * Partial log-likelihood for mixed uncensored observations (unnormalized).
 */
real mixed_uncensored_partial_lpmf(
  array[] int y_obs_slice,
  int start,
  int end,
  array[] int y_smp,
  array[,] int obs_map,
  vector weighted
) {
  int len = end - start + 1;
  vector[len] p;
  for (i in 1:len) {
    int global_idx = start + i - 1;
    int st = obs_map[1, global_idx];
    int en = obs_map[2, global_idx];
    p[i] = sum(segment(weighted, st, en - st + 1));
  }
  return binomial_lupmf(y_obs_slice | y_smp[start:end], p);
}

/**
 * Partial log-likelihood for unmixed censored observations (left or right).
 *
 * Callers pass only the exactly-evaluated group (see `binomial_lcdf_group()`),
 * with `complement` = 1 for right-censored streams (evaluate at 1 - p), else 0.
 */
real unmixed_censored_partial_sum(
  array[] int y_slice,
  int start,
  int end,
  array[] int y_smp,
  array[] int phi_lookup,
  array[] int cdf_lookup,
  vector one_minus_phi,
  vector unrolled_dose_probs,
  int complement
) {
  int len = end - start + 1;
  vector[len] p =
    one_minus_phi[phi_lookup[start:end]] .* unrolled_dose_probs[cdf_lookup[start:end]];
  return binomial_lcdf(y_slice | y_smp[start:end], complement ? 1.0 - p : p);
}

/**
 * Partial log-likelihood for mixed censored observations (left or right).
 *
 * Slices over observation indices so callers can pass only the exactly-evaluated
 * group (see `binomial_lcdf_group()`) while keeping the stream's original arrays.
 *
 * @param idx_slice Slice of observation indices (into `y`, `n`, `obs_map`).
 * @param y Counts: positives (left-censored) or failures n - positive (right).
 * @param n Sample sizes.
 * @param obs_map [2, n_obs] bounds into `weighted`.
 * @param weighted Flattened weighted stratum probabilities.
 * @param complement 1 for right-censored streams (evaluate at 1 - p), else 0.
 */
real mixed_censored_partial_sum(
  array[] int idx_slice,
  int start,
  int end,
  array[] int y,
  array[] int n,
  array[,] int obs_map,
  vector weighted,
  int complement
) {
  return binomial_lcdf(
    y[idx_slice] | n[idx_slice], mixture_probs(idx_slice, obs_map, weighted, complement)
  );
}

/**
 * Non-exact censored log-likelihoods for a mixed stream (Camp-Paulson, y == 0,
 * and y == n - 1), with `complement` = 1 for right-censored streams.
 */
real mixed_nonexact_lp(
  matrix cp_approx,
  array[] int idx_approx,
  vector nv_y0,
  array[] int idx_y0,
  vector nv_ynm1,
  array[] int idx_ynm1,
  array[,] int obs_map,
  vector weighted,
  int complement
) {
  real lp = 0.0;
  if (size(idx_approx) > 0) {
    lp += binomial_lcdf_camp_paulson_precomp(
      cp_approx,
      mixture_probs(idx_approx, obs_map, weighted, complement)
    );
  }
  if (size(idx_y0) > 0) {
    lp += binomial_lcdf_y0(nv_y0, mixture_probs(idx_y0, obs_map, weighted, complement));
  }
  if (size(idx_ynm1) > 0) {
    lp += binomial_lcdf_ynm1(nv_ynm1, mixture_probs(idx_ynm1, obs_map, weighted, complement));
  }
  return lp;
}

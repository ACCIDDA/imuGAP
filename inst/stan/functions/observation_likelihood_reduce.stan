/**
 * @file observation_likelihood_reduce.stan
 * @brief Partial sum reduction kernels for within-chain parallel observation likelihood.
 *
 * Implements typed partial sum callbacks compatible with Stan's `reduce_sum`
 * for unmixed and mixed observation streams across uncensored, right-censored,
 * and left-censored likelihoods.
 */

/**
 * Largest sample size for which the exact `binomial_lcdf` is used.
 *
 * Stan's `binomial_lcdf` returns correct values at any `n`, but its gradient
 * with respect to `p` becomes non-finite for large `n` (finite in all tested
 * cases up to n = 2000; NaN in about half of cases from n = 2500). Censored
 * observations with `n` above this cutoff use `binomial_lcdf_camp_paulson_precomp()`
 * with coefficients precomputed in `transformed data` via `camp_paulson_precomp()`.
 * See the "Numerical approximations" vignette.
 *
 * @return The cutoff (observations with n <= cutoff are evaluated exactly).
 */
int binomial_lcdf_exact_max() {
  return 1500;
}

/**
 * Censored-observation group for one observation.
 *
 * @param y Observed count (for right-censored streams: failures, n - positive).
 * @param n Sample size.
 * @return 0 if `y >= n` (P(Y <= y) = 1, no information), 1 if evaluated
 *   exactly via `binomial_lcdf`, 2 if evaluated with Camp-Paulson, 3 if
 *   `y == 0` (exact `n * log1m(p)`), 4 if `y == n - 1` (exact
 *   `log1m_exp(n * log(p))`).
 */
int binomial_lcdf_group(int y, int n) {
  if (y >= n) {
    return 0;
  }
  if (y == 0) {
    return 3;
  }
  if (y == n - 1) {
    return 4;
  }
  return n <= binomial_lcdf_exact_max() ? 1 : 2;
}

/**
 * Censored-observation group for each observation in a stream.
 */
array[] int binomial_lcdf_groups(array[] int y, array[] int n) {
  int len = size(y);
  array[len] int groups;
  for (i in 1:len) {
    groups[i] = binomial_lcdf_group(y[i], n[i]);
  }
  return groups;
}

/**
 * Counts for censored-observation groups 1..4 in a single pass.
 */
array[] int binomial_lcdf_group_sizes(array[] int groups) {
  array[4] int counts = {0, 0, 0, 0};
  for (i in 1:size(groups)) {
    int g = groups[i];
    if (g >= 1 && g <= 4) {
      counts[g] += 1;
    }
  }
  return counts;
}

/**
 * Indices (into the stream) of observations in `group`, given `groups` from
 * `binomial_lcdf_groups()` and its count `group_size` from
 * `binomial_lcdf_group_sizes()`.
 */
array[] int binomial_lcdf_group_idx(array[] int groups, int group, int group_size) {
  array[group_size] int idx;
  int k = 1;
  for (i in 1:size(groups)) {
    if (groups[i] == group) {
      idx[k] = i;
      k += 1;
    }
  }
  return idx;
}

/**
 * Precompute data-only Camp-Paulson coefficients for observations `idx`.
 *
 * Returns an `[size(idx), 4]` matrix with contiguous columns:
 *   1: a0 = 1 / (9 * (n - y))
 *   2: a1 = 1 - a0
 *   3: c1 = (1 - b) * c, where b = 1 / (9 * (y + 1)), c = cbrt((y + 1) / (n - y))
 *   4: c2 = b * c^2
 */
matrix camp_paulson_precomp(array[] int y, array[] int n, array[] int idx) {
  int len = size(idx);
  matrix[len, 4] coeffs;
  if (len == 0) {
    return coeffs;
  }
  vector[len] yv = to_vector(y[idx]);
  vector[len] k_pos = yv + 1.0;
  vector[len] k_rem = to_vector(n[idx]) - yv;
  vector[len] a0 = inv(9.0 * k_rem);
  vector[len] b = inv(9.0 * k_pos);
  vector[len] c = cbrt(k_pos ./ k_rem);
  coeffs[, 1] = a0;
  coeffs[, 2] = 1.0 - a0;
  coeffs[, 3] = (1.0 - b) .* c;
  coeffs[, 4] = b .* square(c);
  return coeffs;
}

/**
 * Camp-Paulson cube-root approximation to log P(Y <= y), Y ~ Binomial(n, p),
 * summed over observations using coefficients from `camp_paulson_precomp()`.
 *
 * Used for large `n`, where the exact `binomial_lcdf` gradient is unstable.
 */
real binomial_lcdf_camp_paulson_precomp(matrix coeffs, vector p) {
  int len = size(p);
  vector[len] pc = fmin(1.0 - 1e-12, fmax(1e-12, p));
  vector[len] u = cbrt((1.0 - pc) ./ pc);
  return std_normal_lcdf(
    (coeffs[, 3] .* u - coeffs[, 2]) ./ sqrt(coeffs[, 4] .* square(u) + coeffs[, 1])
  );
}

/**
 * Scalar/vectorized Camp-Paulson cube-root approximation to log P(Y <= y),
 * Y ~ Binomial(n, p), without precomputation. Requires y < n.
 */
real binomial_lcdf_camp_paulson(array[] int y, array[] int n, vector p) {
  int len = size(y);
  vector[len] yv = to_vector(y);
  vector[len] k_pos = yv + 1.0;
  vector[len] k_rem = to_vector(n) - yv;
  vector[len] a = inv(9.0 * k_rem);
  vector[len] b = inv(9.0 * k_pos);
  vector[len] pc = fmin(1.0 - 1e-12, fmax(1e-12, p));
  vector[len] r = cbrt((k_pos ./ k_rem) .* ((1.0 - pc) ./ pc));
  return std_normal_lcdf(((1.0 - b) .* r - (1.0 - a)) ./ sqrt(b .* square(r) + a));
}

/**
 * Exact log P(Y <= 0 | n, p) = n * log1m(p), summed over observations.
 */
real binomial_lcdf_y0(vector nv, vector p) {
  vector[size(p)] pc = fmin(1.0 - 1e-12, fmax(1e-12, p));
  return dot_product(nv, log1m(pc));
}

/**
 * Exact log P(Y <= n - 1 | n, p) = log1m_exp(n * log(p)), summed over
 * observations.
 */
real binomial_lcdf_ynm1(vector nv, vector p) {
  vector[size(p)] pc = fmin(1.0 - 1e-12, fmax(1e-12, p));
  return sum(log1m_exp(nv .* log(pc)));
}

/**
 * Log P(Y <= y | n, p) for a single observation, applying the same exact /
 * approximate split as the model block. Used for pointwise log-likelihoods.
 */
real binomial_lcdf_stable(int y, int n, real p) {
  int group = binomial_lcdf_group(y, n);
  if (group == 0) {
    return 0.0;
  }
  if (group == 1) {
    return binomial_lcdf(y | n, p);
  }
  if (group == 3) {
    return binomial_lcdf_y0([n]', [p]');
  }
  if (group == 4) {
    return binomial_lcdf_ynm1([n]', [p]');
  }
  return binomial_lcdf_camp_paulson({y}, {n}, [p]');
}

/**
 * Vectorized `binomial_lcdf_stable()` for pointwise log-likelihoods.
 */
vector binomial_lcdf_stable_vec(array[] int y, array[] int n, vector p) {
  int len = size(y);
  vector[len] out;
  for (i in 1:len) {
    out[i] = binomial_lcdf_stable(y[i], n[i], p[i]);
  }
  return out;
}

/**
 * Mixture probability for each observation in `idx`, from flattened weighted
 * stratum probabilities and per-observation [start, end] bounds.
 */
vector mixture_probs(array[] int idx, array[,] int obs_map, vector weighted) {
  vector[size(idx)] p;
  for (k in 1:size(idx)) {
    int st = obs_map[1, idx[k]];
    int en = obs_map[2, idx[k]];
    p[k] = sum(segment(weighted, st, en - st + 1));
  }
  return p;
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
  real lp = 0.0;
  int len = end - start + 1;
  for (i in 1:len) {
    int global_idx = start + i - 1;
    int st = obs_map[1, global_idx];
    int en = obs_map[2, global_idx];
    real p_i = sum(segment(weighted, st, en - st + 1));
    lp += binomial_lupmf(y_obs_slice[i] | y_smp[global_idx], p_i);
  }
  return lp;
}

/**
 * Partial log-likelihood for unmixed right-censored observations.
 *
 * Callers pass only the exactly-evaluated group (see `binomial_lcdf_group()`).
 */
real unmixed_right_partial_lcdf(
  array[] int y_fail_slice,
  int start,
  int end,
  array[] int y_smp,
  array[] int phi_lookup,
  array[] int cdf_lookup,
  vector phi,
  vector unrolled_dose_probs
) {
  int len = end - start + 1;
  vector[len] p =
    (1.0 - phi[phi_lookup[start:end]]) .* unrolled_dose_probs[cdf_lookup[start:end]];
  return binomial_lcdf(y_fail_slice | y_smp[start:end], 1.0 - p);
}


/**
 * Partial log-likelihood for unmixed left-censored observations.
 *
 * Callers pass only the exactly-evaluated group (see `binomial_lcdf_group()`).
 */
real unmixed_left_partial_lcdf(
  array[] int y_obs_slice,
  int start,
  int end,
  array[] int y_smp,
  array[] int phi_lookup,
  array[] int cdf_lookup,
  vector phi,
  vector unrolled_dose_probs
) {
  int len = end - start + 1;
  vector[len] p =
    (1.0 - phi[phi_lookup[start:end]]) .* unrolled_dose_probs[cdf_lookup[start:end]];
  return binomial_lcdf(y_obs_slice | y_smp[start:end], p);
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
  vector[size(idx_slice)] p = mixture_probs(idx_slice, obs_map, weighted);
  if (complement) {
    p = 1.0 - p;
  }
  return binomial_lcdf(y[idx_slice] | n[idx_slice], p);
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
    vector[size(idx_approx)] p = mixture_probs(idx_approx, obs_map, weighted);
    lp += binomial_lcdf_camp_paulson_precomp(cp_approx, complement ? 1.0 - p : p);
  }
  if (size(idx_y0) > 0) {
    vector[size(idx_y0)] p = mixture_probs(idx_y0, obs_map, weighted);
    lp += binomial_lcdf_y0(nv_y0, complement ? 1.0 - p : p);
  }
  if (size(idx_ynm1) > 0) {
    vector[size(idx_ynm1)] p = mixture_probs(idx_ynm1, obs_map, weighted);
    lp += binomial_lcdf_ynm1(nv_ynm1, complement ? 1.0 - p : p);
  }
  return lp;
}

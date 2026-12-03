/**
 * @file censored_split_precomp.stan
 * @brief Pre-iteration (transformed data) censored-likelihood splitting & precomputation.
 *
 * Groups censored observations once in `transformed data` into exact
 * (`n <= binomial_lcdf_exact_max()`), Camp-Paulson
 * (`n > binomial_lcdf_exact_max()`), and exact endpoint (`y == 0`, `y == n - 1`)
 * streams, and precomputes data-only Camp-Paulson coefficients. Uninformative
 * observations (`y >= n`) are rejected in `binomial_lcdf_group()`.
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
 * @return 1 if evaluated exactly via `binomial_lcdf`, 2 if evaluated with
 *   Camp-Paulson, 3 if `y == 0` (exact `n * log1m(p)`), 4 if `y == n - 1`
 *   (exact `log1m_exp(n * log(p))`). Rejects `y >= n` (uninformative).
 */
int binomial_lcdf_group(int y, int n) {
  if (y >= n) {
    reject(
      "Uninformative censored observation (y >= n: y = ", y, ", n = ", n,
      ") must be dropped before Stan"
    );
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
    counts[groups[i]] += 1;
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

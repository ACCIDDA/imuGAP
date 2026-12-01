/**
 * @file pointwise_log_lik.stan
 * @brief Post-iteration (generated quantities) pointwise censored log-likelihood helpers.
 *
 * Applies the same exact / Camp-Paulson / endpoint split as the model block
 * for PSIS-LOO and WAIC. Requires `binomial_lcdf_group()` from
 * `censored_split_precomp.stan` and `binomial_lcdf_y0()`, `binomial_lcdf_ynm1()`
 * from `observation_likelihood_reduce.stan`.
 */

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

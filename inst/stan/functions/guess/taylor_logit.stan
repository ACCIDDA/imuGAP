/**
 * @file taylor_logit.stan
 * @brief Taylor series shift guess implementations for logit link.
 */

/**
 * Approximate logit link aggregation shift via 2nd-order Taylor expansion.
 *
 * @param eta0 Vector of baseline parent coordinates on logit scale (length `n_cohort`).
 * @param p0 Vector of baseline target probabilities (length `n_cohort`).
 * @param w Vector of child weights summing to 1 (length `K`).
 * @param delta Vector of relative child offsets on logit scale (length `K`).
 * @return Vector of 2nd-order shift approximations mu (length `n_cohort`).
 */
vector guess_shift_taylor2_logit(
  vector eta0,
  vector p0,
  data vector w,
  vector delta
) {
  real m2 = dot_product(w, square(delta));
  return 0.5 * m2 * (2.0 * p0 - 1.0);
}

/**
 * Approximate logit link aggregation shift via 4th-order Taylor expansion.
 *
 * @param eta0 Vector of baseline parent coordinates on logit scale (length `n_cohort`).
 * @param p0 Vector of baseline target probabilities (length `n_cohort`).
 * @param w Vector of child weights summing to 1 (length `K`).
 * @param delta Vector of relative child offsets on logit scale (length `K`).
 * @return Vector of 4th-order shift approximations mu (length `n_cohort`).
 */
vector guess_shift_taylor4_logit(
  vector eta0,
  vector p0,
  data vector w,
  vector delta
) {
  int C = num_elements(p0);
  int K = num_elements(w);
  vector[K] delta2 = square(delta);
  real m2 = dot_product(w, delta2);
  real m3 = dot_product(w, delta .* delta2);
  real m4 = dot_product(w, square(delta2));

  vector[C] v = 2.0 * p0 - 1.0;
  vector[C] q = p0 - square(p0);

  vector[C] mu2 = 0.5 * m2 * v;
  // Factored -(1 - 6q)/6, (1 - 12q)/24, and -3(1 - 8q)/24 in q = p0*(1 - p0)
  vector[C] mu3 = m3 * (q - 1.0 / 6.0);
  vector[C] mu4 = v .* (m4 * (1.0 / 24.0 - 0.5 * q) + square(m2) * (q - 0.125));

  return mu2 + mu3 + mu4;
}


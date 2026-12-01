// Unmixed: exact group via reduce_sum (vectorized binomial_lcdf), large-n group
// via the vectorized Camp-Paulson approximation. See transformed_data/censored_split.stan.
if (n_exact_unmixed_left > 0) {
  target += reduce_sum(
    unmixed_left_partial_lcdf,
    y_obs_exact_unmixed_left,
    max(1, n_exact_unmixed_left / (4 * num_threads)),
    y_smp_exact_unmixed_left,
    phi_lookup_exact_unmixed_left,
    cdf_lookup_exact_unmixed_left,
    phi,
    unrolled_dose_probs
  );
}
if (n_approx_unmixed_left > 0) {
  target += binomial_lcdf_camp_paulson_precomp(
    cp_approx_unmixed_left,
    (1.0 - phi[phi_lookup_approx_unmixed_left]) .*
      unrolled_dose_probs[cdf_lookup_approx_unmixed_left]
  );
}
if (n_y0_unmixed_left > 0) {
  target += binomial_lcdf_y0(
    nv_y0_unmixed_left,
    (1.0 - phi[phi_lookup_y0_unmixed_left]) .*
      unrolled_dose_probs[cdf_lookup_y0_unmixed_left]
  );
}
if (n_ynm1_unmixed_left > 0) {
  target += binomial_lcdf_ynm1(
    nv_ynm1_unmixed_left,
    (1.0 - phi[phi_lookup_ynm1_unmixed_left]) .*
      unrolled_dose_probs[cdf_lookup_ynm1_unmixed_left]
  );
}
if (n_obs_mixed_left > 0) {
  vector[n_weights_mixed_left] weighted_left =
    weights_mixed_left .*
    (1.0 - phi[phi_lookup_mixed_left]) .*
    unrolled_dose_probs[cdf_lookup_mixed_left];
  if (n_exact_mixed_left > 0) {
    target += reduce_sum(
      mixed_censored_partial_sum,
      idx_exact_mixed_left,
      max(1, n_exact_mixed_left / (4 * num_threads)),
      y_obs_mixed_left,
      y_smp_mixed_left,
      obs_map_mixed_left,
      weighted_left,
      0
    );
  }
  if (n_approx_mixed_left > 0) {
    target += binomial_lcdf_camp_paulson_precomp(
      cp_approx_mixed_left,
      mixture_probs(idx_approx_mixed_left, obs_map_mixed_left, weighted_left)
    );
  }
  if (n_y0_mixed_left > 0) {
    target += binomial_lcdf_y0(
      nv_y0_mixed_left,
      mixture_probs(idx_y0_mixed_left, obs_map_mixed_left, weighted_left)
    );
  }
  if (n_ynm1_mixed_left > 0) {
    target += binomial_lcdf_ynm1(
      nv_ynm1_mixed_left,
      mixture_probs(idx_ynm1_mixed_left, obs_map_mixed_left, weighted_left)
    );
  }
}

// Unmixed: exact group via reduce_sum (vectorized binomial_lcdf), large-n group
// via the vectorized Camp-Paulson approximation. See transformed_data/censored_split.stan.
if (n_exact_unmixed_right > 0) {
  target += reduce_sum(
    unmixed_right_partial_lcdf,
    y_fail_exact_unmixed_right,
    max(1, n_exact_unmixed_right / (4 * num_threads)),
    y_smp_exact_unmixed_right,
    phi_lookup_exact_unmixed_right,
    cdf_lookup_exact_unmixed_right,
    phi,
    unrolled_dose_probs
  );
}
if (n_approx_unmixed_right > 0) {
  target += binomial_lcdf_camp_paulson_precomp(
    cp_approx_unmixed_right,
    1.0 -
      (1.0 - phi[phi_lookup_approx_unmixed_right]) .*
        unrolled_dose_probs[cdf_lookup_approx_unmixed_right]
  );
}
if (n_y0_unmixed_right > 0) {
  target += binomial_lcdf_y0(
    nv_y0_unmixed_right,
    1.0 -
      (1.0 - phi[phi_lookup_y0_unmixed_right]) .*
        unrolled_dose_probs[cdf_lookup_y0_unmixed_right]
  );
}
if (n_ynm1_unmixed_right > 0) {
  target += binomial_lcdf_ynm1(
    nv_ynm1_unmixed_right,
    1.0 -
      (1.0 - phi[phi_lookup_ynm1_unmixed_right]) .*
        unrolled_dose_probs[cdf_lookup_ynm1_unmixed_right]
  );
}
if (n_obs_mixed_right > 0) {
  vector[n_weights_mixed_right] weighted_right =
    weights_mixed_right .*
    (1.0 - phi[phi_lookup_mixed_right]) .*
    unrolled_dose_probs[cdf_lookup_mixed_right];
  if (n_exact_mixed_right > 0) {
    target += reduce_sum(
      mixed_censored_partial_sum,
      idx_exact_mixed_right,
      max(1, n_exact_mixed_right / (4 * num_threads)),
      y_fail_mixed_right,
      y_smp_mixed_right,
      obs_map_mixed_right,
      weighted_right,
      1
    );
  }
  if (n_approx_mixed_right > 0) {
    target += binomial_lcdf_camp_paulson_precomp(
      cp_approx_mixed_right,
      1.0 - mixture_probs(idx_approx_mixed_right, obs_map_mixed_right, weighted_right)
    );
  }
  if (n_y0_mixed_right > 0) {
    target += binomial_lcdf_y0(
      nv_y0_mixed_right,
      1.0 - mixture_probs(idx_y0_mixed_right, obs_map_mixed_right, weighted_right)
    );
  }
  if (n_ynm1_mixed_right > 0) {
    target += binomial_lcdf_ynm1(
      nv_ynm1_mixed_right,
      1.0 - mixture_probs(idx_ynm1_mixed_right, obs_map_mixed_right, weighted_right)
    );
  }
}

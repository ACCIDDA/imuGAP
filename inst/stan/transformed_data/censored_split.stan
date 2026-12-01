/**
 * @file censored_split.stan
 * @brief Split censored observation streams into exact / approximate groups.
 *
 * Group 1 (n <= binomial_lcdf_exact_max()) uses the exact, vectorized
 * `binomial_lcdf`; group 2 (larger n) uses `binomial_lcdf_camp_paulson()`.
 * Observations with y >= n (P = 1, no information) are in neither group.
 * Unmixed streams get split copies of their data and lookups; mixed streams get
 * index arrays into their original arrays. Splitting happens once here so the
 * model block can make one vectorized call per group.
 */

// --- Unmixed right-censored (y = failures) ---
array[binomial_lcdf_group_size(y_fail_unmixed_right, y_smp_unmixed_right, 1)] int idx_exact_unmixed_right =
  binomial_lcdf_group_idx(y_fail_unmixed_right, y_smp_unmixed_right, 1);
int n_exact_unmixed_right = size(idx_exact_unmixed_right);
array[binomial_lcdf_group_size(y_fail_unmixed_right, y_smp_unmixed_right, 2)] int idx_approx_unmixed_right =
  binomial_lcdf_group_idx(y_fail_unmixed_right, y_smp_unmixed_right, 2);
int n_approx_unmixed_right = size(idx_approx_unmixed_right);
array[binomial_lcdf_group_size(y_fail_unmixed_right, y_smp_unmixed_right, 3)] int idx_y0_unmixed_right =
  binomial_lcdf_group_idx(y_fail_unmixed_right, y_smp_unmixed_right, 3);
int n_y0_unmixed_right = size(idx_y0_unmixed_right);
array[binomial_lcdf_group_size(y_fail_unmixed_right, y_smp_unmixed_right, 4)] int idx_ynm1_unmixed_right =
  binomial_lcdf_group_idx(y_fail_unmixed_right, y_smp_unmixed_right, 4);
int n_ynm1_unmixed_right = size(idx_ynm1_unmixed_right);
array[n_exact_unmixed_right] int y_fail_exact_unmixed_right = y_fail_unmixed_right[idx_exact_unmixed_right];
array[n_exact_unmixed_right] int y_smp_exact_unmixed_right = y_smp_unmixed_right[idx_exact_unmixed_right];
array[n_exact_unmixed_right] int phi_lookup_exact_unmixed_right = phi_lookup_unmixed_right[idx_exact_unmixed_right];
array[n_exact_unmixed_right] int cdf_lookup_exact_unmixed_right = cdf_lookup_unmixed_right[idx_exact_unmixed_right];
array[n_approx_unmixed_right] int phi_lookup_approx_unmixed_right = phi_lookup_unmixed_right[idx_approx_unmixed_right];
array[n_approx_unmixed_right] int cdf_lookup_approx_unmixed_right = cdf_lookup_unmixed_right[idx_approx_unmixed_right];
matrix[n_approx_unmixed_right, 4] cp_approx_unmixed_right =
  camp_paulson_precomp(y_fail_unmixed_right, y_smp_unmixed_right, idx_approx_unmixed_right);
vector[n_y0_unmixed_right] nv_y0_unmixed_right = to_vector(y_smp_unmixed_right[idx_y0_unmixed_right]);
array[n_y0_unmixed_right] int phi_lookup_y0_unmixed_right = phi_lookup_unmixed_right[idx_y0_unmixed_right];
array[n_y0_unmixed_right] int cdf_lookup_y0_unmixed_right = cdf_lookup_unmixed_right[idx_y0_unmixed_right];
vector[n_ynm1_unmixed_right] nv_ynm1_unmixed_right = to_vector(y_smp_unmixed_right[idx_ynm1_unmixed_right]);
array[n_ynm1_unmixed_right] int phi_lookup_ynm1_unmixed_right = phi_lookup_unmixed_right[idx_ynm1_unmixed_right];
array[n_ynm1_unmixed_right] int cdf_lookup_ynm1_unmixed_right = cdf_lookup_unmixed_right[idx_ynm1_unmixed_right];

// --- Mixed right-censored (index arrays only) ---
array[binomial_lcdf_group_size(y_fail_mixed_right, y_smp_mixed_right, 1)] int idx_exact_mixed_right =
  binomial_lcdf_group_idx(y_fail_mixed_right, y_smp_mixed_right, 1);
int n_exact_mixed_right = size(idx_exact_mixed_right);
array[binomial_lcdf_group_size(y_fail_mixed_right, y_smp_mixed_right, 2)] int idx_approx_mixed_right =
  binomial_lcdf_group_idx(y_fail_mixed_right, y_smp_mixed_right, 2);
int n_approx_mixed_right = size(idx_approx_mixed_right);
array[binomial_lcdf_group_size(y_fail_mixed_right, y_smp_mixed_right, 3)] int idx_y0_mixed_right =
  binomial_lcdf_group_idx(y_fail_mixed_right, y_smp_mixed_right, 3);
int n_y0_mixed_right = size(idx_y0_mixed_right);
array[binomial_lcdf_group_size(y_fail_mixed_right, y_smp_mixed_right, 4)] int idx_ynm1_mixed_right =
  binomial_lcdf_group_idx(y_fail_mixed_right, y_smp_mixed_right, 4);
int n_ynm1_mixed_right = size(idx_ynm1_mixed_right);
matrix[n_approx_mixed_right, 4] cp_approx_mixed_right =
  camp_paulson_precomp(y_fail_mixed_right, y_smp_mixed_right, idx_approx_mixed_right);
vector[n_y0_mixed_right] nv_y0_mixed_right = to_vector(y_smp_mixed_right[idx_y0_mixed_right]);
vector[n_ynm1_mixed_right] nv_ynm1_mixed_right = to_vector(y_smp_mixed_right[idx_ynm1_mixed_right]);

// --- Unmixed left-censored (y = positives) ---
array[binomial_lcdf_group_size(y_obs_unmixed_left, y_smp_unmixed_left, 1)] int idx_exact_unmixed_left =
  binomial_lcdf_group_idx(y_obs_unmixed_left, y_smp_unmixed_left, 1);
int n_exact_unmixed_left = size(idx_exact_unmixed_left);
array[binomial_lcdf_group_size(y_obs_unmixed_left, y_smp_unmixed_left, 2)] int idx_approx_unmixed_left =
  binomial_lcdf_group_idx(y_obs_unmixed_left, y_smp_unmixed_left, 2);
int n_approx_unmixed_left = size(idx_approx_unmixed_left);
array[binomial_lcdf_group_size(y_obs_unmixed_left, y_smp_unmixed_left, 3)] int idx_y0_unmixed_left =
  binomial_lcdf_group_idx(y_obs_unmixed_left, y_smp_unmixed_left, 3);
int n_y0_unmixed_left = size(idx_y0_unmixed_left);
array[binomial_lcdf_group_size(y_obs_unmixed_left, y_smp_unmixed_left, 4)] int idx_ynm1_unmixed_left =
  binomial_lcdf_group_idx(y_obs_unmixed_left, y_smp_unmixed_left, 4);
int n_ynm1_unmixed_left = size(idx_ynm1_unmixed_left);
array[n_exact_unmixed_left] int y_obs_exact_unmixed_left = y_obs_unmixed_left[idx_exact_unmixed_left];
array[n_exact_unmixed_left] int y_smp_exact_unmixed_left = y_smp_unmixed_left[idx_exact_unmixed_left];
array[n_exact_unmixed_left] int phi_lookup_exact_unmixed_left = phi_lookup_unmixed_left[idx_exact_unmixed_left];
array[n_exact_unmixed_left] int cdf_lookup_exact_unmixed_left = cdf_lookup_unmixed_left[idx_exact_unmixed_left];
array[n_approx_unmixed_left] int phi_lookup_approx_unmixed_left = phi_lookup_unmixed_left[idx_approx_unmixed_left];
array[n_approx_unmixed_left] int cdf_lookup_approx_unmixed_left = cdf_lookup_unmixed_left[idx_approx_unmixed_left];
matrix[n_approx_unmixed_left, 4] cp_approx_unmixed_left =
  camp_paulson_precomp(y_obs_unmixed_left, y_smp_unmixed_left, idx_approx_unmixed_left);
vector[n_y0_unmixed_left] nv_y0_unmixed_left = to_vector(y_smp_unmixed_left[idx_y0_unmixed_left]);
array[n_y0_unmixed_left] int phi_lookup_y0_unmixed_left = phi_lookup_unmixed_left[idx_y0_unmixed_left];
array[n_y0_unmixed_left] int cdf_lookup_y0_unmixed_left = cdf_lookup_unmixed_left[idx_y0_unmixed_left];
vector[n_ynm1_unmixed_left] nv_ynm1_unmixed_left = to_vector(y_smp_unmixed_left[idx_ynm1_unmixed_left]);
array[n_ynm1_unmixed_left] int phi_lookup_ynm1_unmixed_left = phi_lookup_unmixed_left[idx_ynm1_unmixed_left];
array[n_ynm1_unmixed_left] int cdf_lookup_ynm1_unmixed_left = cdf_lookup_unmixed_left[idx_ynm1_unmixed_left];

// --- Mixed left-censored (index arrays only) ---
array[binomial_lcdf_group_size(y_obs_mixed_left, y_smp_mixed_left, 1)] int idx_exact_mixed_left =
  binomial_lcdf_group_idx(y_obs_mixed_left, y_smp_mixed_left, 1);
int n_exact_mixed_left = size(idx_exact_mixed_left);
array[binomial_lcdf_group_size(y_obs_mixed_left, y_smp_mixed_left, 2)] int idx_approx_mixed_left =
  binomial_lcdf_group_idx(y_obs_mixed_left, y_smp_mixed_left, 2);
int n_approx_mixed_left = size(idx_approx_mixed_left);
array[binomial_lcdf_group_size(y_obs_mixed_left, y_smp_mixed_left, 3)] int idx_y0_mixed_left =
  binomial_lcdf_group_idx(y_obs_mixed_left, y_smp_mixed_left, 3);
int n_y0_mixed_left = size(idx_y0_mixed_left);
array[binomial_lcdf_group_size(y_obs_mixed_left, y_smp_mixed_left, 4)] int idx_ynm1_mixed_left =
  binomial_lcdf_group_idx(y_obs_mixed_left, y_smp_mixed_left, 4);
int n_ynm1_mixed_left = size(idx_ynm1_mixed_left);
matrix[n_approx_mixed_left, 4] cp_approx_mixed_left =
  camp_paulson_precomp(y_obs_mixed_left, y_smp_mixed_left, idx_approx_mixed_left);
vector[n_y0_mixed_left] nv_y0_mixed_left = to_vector(y_smp_mixed_left[idx_y0_mixed_left]);
vector[n_ynm1_mixed_left] nv_ynm1_mixed_left = to_vector(y_smp_mixed_left[idx_ynm1_mixed_left]);

functions {
#include alt_fns.stan
}
data { int N; int G; array[N] int y; array[N] int n; array[N] int g; int which; }
transformed data {
  vector[N] nv = to_vector(n);
  vector[N] yv = to_vector(y);
  vector[N] sqrt_n = sqrt(nv);
  vector[N] y_scaled = (yv + 0.5) ./ sqrt_n;
  real logi_scale = pi() / sqrt(3.0);
  vector[N] logi_y_scaled = logi_scale * y_scaled;
  vector[N] logi_sqrt_n = logi_scale * sqrt_n;
  vector[N] k_pos = yv + 1.0;
  vector[N] k_rem = nv - yv;
  array[N] int lo_idx = window_lse_lo(y, n, 10.0);
  array[N] int win_len = window_lse_len(y, lo_idx);
  matrix[sum(win_len), 2] win_data = window_lse_precomp(y, n, lo_idx, win_len, sum(win_len));
  matrix[N, 4] cp_coeffs = camp_paulson_precomp(y, n);
}
parameters { vector[G] theta; }
model {
  vector[N] p = inv_logit(theta[g]);
  if (which == 1) target += lcdf_normal_cc(y_scaled, sqrt_n, p);
  else if (which == 2) target += lcdf_camp_paulson(cp_coeffs, p);
  else if (which == 3) target += lcdf_window_lse(nv, win_len, win_data, p);
  else if (which == 4) target += lcdf_logistic_cc(logi_y_scaled, logi_sqrt_n, p);
  else if (which == 5) target += lcdf_poisson(y, nv, p);
  else if (which == 6) target += lcdf_beta(k_pos, k_rem, p);
  else target += binomial_lcdf(y | n, p);
}

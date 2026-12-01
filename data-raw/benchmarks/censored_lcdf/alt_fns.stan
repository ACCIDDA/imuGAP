real lcdf_normal_cc(vector y_scaled, vector sqrt_n, vector p) {
  return std_normal_lcdf((y_scaled - sqrt_n .* p) ./ sqrt(fmax(p .* (1.0 - p), 1e-12)));
}
matrix camp_paulson_precomp(array[] int y, array[] int n) {
  int len = size(y);
  matrix[len, 4] coeffs;
  vector[len] yv = to_vector(y);
  vector[len] k_pos = yv + 1.0;
  vector[len] k_rem = to_vector(n) - yv;
  vector[len] a0 = inv(9.0 * k_rem);
  vector[len] b = inv(9.0 * k_pos);
  vector[len] c = cbrt(k_pos ./ k_rem);
  coeffs[, 1] = a0;
  coeffs[, 2] = 1.0 - a0;
  coeffs[, 3] = (1.0 - b) .* c;
  coeffs[, 4] = b .* square(c);
  return coeffs;
}
real lcdf_camp_paulson(matrix coeffs, vector p) {
  vector[size(p)] pc = fmin(1.0 - 1e-12, fmax(1e-12, p));
  vector[size(p)] u = cbrt((1.0 - pc) ./ pc);
  return std_normal_lcdf(
    (coeffs[, 3] .* u - coeffs[, 2]) ./ sqrt(coeffs[, 4] .* square(u) + coeffs[, 1])
  );
}
array[] int window_lse_lo(data array[] int y, data array[] int n, data real k_sd) {
  array[size(y)] int lo;
  for (i in 1:size(y)) {
    int w = to_int(ceil(k_sd * sqrt(n[i] / 4.0)));
    lo[i] = max(0, y[i] - w);
  }
  return lo;
}
array[] int window_lse_len(data array[] int y, data array[] int lo) {
  array[size(y)] int len;
  for (i in 1:size(y)) {
    len[i] = y[i] - lo[i] + 1;
  }
  return len;
}
matrix window_lse_precomp(
  data array[] int y,
  data array[] int n,
  data array[] int lo,
  data array[] int len,
  data int total_len
) {
  matrix[total_len, 2] win_data;
  int pos = 1;
  for (i in 1:size(y)) {
    int m = len[i];
    vector[m] k_vec = linspaced_vector(m, lo[i], y[i]);
    win_data[pos : pos + m - 1, 1] = k_vec;
    win_data[pos : pos + m - 1, 2] =
      lgamma(n[i] + 1.0) - lgamma(k_vec + 1.0) - lgamma(n[i] - k_vec + 1.0);
    pos += m;
  }
  return win_data;
}
real lcdf_window_lse(vector nv, array[] int win_len, matrix win_data, vector p) {
  int N = size(p);
  vector[N] eta = logit(p);
  vector[rows(win_data)] win_k = win_data[, 1];
  vector[rows(win_data)] win_lc = win_data[, 2];
  real lp = dot_product(nv, log1m(p));
  int pos = 1;
  for (i in 1:N) {
    int m = win_len[i];
    lp += log_sum_exp(segment(win_lc, pos, m) + segment(win_k, pos, m) * eta[i]);
    pos += m;
  }
  return lp;
}
real lcdf_logistic_cc(vector logi_y_scaled, vector logi_sqrt_n, vector p) {
  vector[size(p)] z = (logi_y_scaled - logi_sqrt_n .* p) ./ sqrt(fmax(p .* (1.0 - p), 1e-12));
  return -sum(log1p_exp(-z));
}
real lcdf_poisson(array[] int y, vector nv, vector p) {
  return poisson_lcdf(y | nv .* p);
}
real lcdf_beta(vector k_pos, vector k_rem, vector p) {
  return beta_lccdf(p | k_pos, k_rem);
}

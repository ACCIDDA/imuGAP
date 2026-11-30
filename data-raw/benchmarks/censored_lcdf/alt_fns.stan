real lcdf_normal_cc(array[] int y, array[] int n, vector p) {
  vector[size(y)] nv = to_vector(n);
  return std_normal_lcdf((to_vector(y) + 0.5 - nv .* p) ./ sqrt(nv .* p .* (1.0 - p)));
}
real lcdf_camp_paulson(array[] int y, array[] int n, vector p) {
  vector[size(y)] yv = to_vector(y);
  vector[size(y)] nv = to_vector(n);
  vector[size(y)] a = inv(9.0 * (nv - yv));
  vector[size(y)] b = inv(9.0 * (yv + 1.0));
  vector[size(y)] r = cbrt((yv + 1.0) .* (1.0 - p) ./ ((nv - yv) .* p));
  return std_normal_lcdf(((1.0 - b) .* r - (1.0 - a)) ./ sqrt(b .* square(r) + a));
}
real lcdf_window_lse(array[] int y, array[] int n, vector p, data real k_sd) {
  // window [y - W, y] with W = k_sd * sqrt(n / 4) (data-only, conservative)
  real lp = 0;
  for (i in 1:size(y)) {
    int w = to_int(ceil(k_sd * sqrt(n[i] / 4.0)));
    int lo = max(0, y[i] - w);
    vector[y[i] - lo + 1] terms;
    for (k in lo:y[i]) terms[k - lo + 1] = binomial_lpmf(k | n[i], p[i]);
    lp += log_sum_exp(terms);
  }
  return lp;
}

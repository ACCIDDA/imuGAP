// As in PR #178 (renamed): branch per observation
real binomial_lcdf_stable(int y, int n, real p) {
  int n_exact_max = 1500;
  if (y >= n) return 0.0;
  if (n < n_exact_max) return binomial_lcdf(y | n, p);
  real mu = n * p;
  real sd = sqrt(fmax(n * p * (1.0 - p), 1e-12));
  return std_normal_lcdf((y + 0.5 - mu) / sd);
}
// Vectorized normal approximation for a block of large-n observations
real binomial_lcdf_normal_approx(array[] int y, array[] int n, vector p) {
  vector[size(y)] nv = to_vector(n);
  vector[size(y)] mu = nv .* p;
  vector[size(y)] sd = sqrt(fmax(nv .* p .* (1.0 - p), 1e-12));
  return std_normal_lcdf((to_vector(y) + 0.5 - mu) ./ sd);
}

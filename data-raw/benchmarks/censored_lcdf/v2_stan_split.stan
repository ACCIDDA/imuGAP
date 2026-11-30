functions {
#include common_fns.stan
}
data { int N; int G; array[N] int y; array[N] int n; array[N] int g; }
transformed data {
  int n_exact_max = 1500;
  int N_s = 0;
  for (i in 1:N) N_s += (n[i] < n_exact_max);
  int N_l = N - N_s;
  array[N_s] int idx_s; array[N_l] int idx_l;
  { int a = 1; int b = 1;
    for (i in 1:N) { if (n[i] < n_exact_max) { idx_s[a] = i; a += 1; } else { idx_l[b] = i; b += 1; } } }
  array[N_s] int y_s = y[idx_s]; array[N_s] int n_s = n[idx_s];
  array[N_l] int y_l = y[idx_l]; array[N_l] int n_l = n[idx_l];
}
parameters { vector[G] theta; }
model {
  vector[N] p = inv_logit(theta[g]);
  if (N_s > 0) target += binomial_lcdf(y_s | n_s, p[idx_s]);
  if (N_l > 0) target += binomial_lcdf_normal_approx(y_l, n_l, p[idx_l]);
}

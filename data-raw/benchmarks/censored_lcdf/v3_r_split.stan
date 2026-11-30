functions {
#include common_fns.stan
}
data {
  int G;
  int N_s; array[N_s] int y_s; array[N_s] int n_s; array[N_s] int g_s;
  int N_l; array[N_l] int y_l; array[N_l] int n_l; array[N_l] int g_l;
}
parameters { vector[G] theta; }
model {
  if (N_s > 0) target += binomial_lcdf(y_s | n_s, inv_logit(theta[g_s]));
  if (N_l > 0) target += binomial_lcdf_normal_approx(y_l, n_l, inv_logit(theta[g_l]));
}

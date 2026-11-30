functions {
#include common_fns.stan
}
data { int N; int G; array[N] int y; array[N] int n; array[N] int g; }
parameters { vector[G] theta; }
model {
  vector[N] p = inv_logit(theta[g]);
  for (i in 1:N) target += binomial_lcdf_stable(y[i], n[i], p[i]);
}

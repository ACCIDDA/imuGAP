functions {
#include alt_fns.stan
}
data { int N; int G; array[N] int y; array[N] int n; array[N] int g; int which; }
parameters { vector[G] theta; }
model {
  vector[N] p = inv_logit(theta[g]);
  if (which == 1) target += lcdf_normal_cc(y, n, p);
  else if (which == 2) target += lcdf_camp_paulson(y, n, p);
  else target += lcdf_window_lse(y, n, p, 10);
}

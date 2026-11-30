data { int N; array[N] int y; array[N] int n; int which; }
parameters { real<lower=0, upper=1> p; }
model {
  if (which == 1) target += binomial_lcdf(y | n, rep_vector(p, N));
  else target += beta_lcdf(rep_vector(1 - p, N) | to_vector(n) - to_vector(y), to_vector(y) + 1);
}

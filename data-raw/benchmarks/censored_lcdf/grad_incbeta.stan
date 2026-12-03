data { int N; array[N] int y; array[N] int n; int which; }
parameters { real<lower=0, upper=1> p; }
model {
  if (which == 1) target += binomial_lcdf(y | n, rep_vector(p, N));
  else for (i in 1:N) target += log(inc_beta(n[i] - y[i], y[i] + 1, 1 - p));
}

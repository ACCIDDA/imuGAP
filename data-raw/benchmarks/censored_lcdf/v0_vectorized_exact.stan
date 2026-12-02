data { int N; int G; array[N] int y; array[N] int n; array[N] int g; }
parameters { vector[G] theta; }
model { target += binomial_lcdf(y | n, inv_logit(theta[g])); }

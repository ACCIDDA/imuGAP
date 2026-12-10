skip_if_not_installed("rstan")
#' "functions/observation_likelihood_reduce.stan" defines the censored-likelihood
#' helpers used by the exact / approximate split:
#'   - `binomial_lcdf_exact_max()`: sample-size cutoff for the exact `binomial_lcdf`
#'   - `binomial_lcdf_group()`, `binomial_lcdf_groups()`,
#'     `binomial_lcdf_group_sizes()`, `binomial_lcdf_group_idx()`
#'   - `camp_paulson_precomp()`, `binomial_lcdf_camp_paulson_precomp()`:
#'     precomputed Camp-Paulson (large n)
#'   - `binomial_lcdf_stable()`: scalar version applying the same split
#'   - `mixture_probs()`, `mixed_censored_partial_sum()`

target <- "functions/censored_split_precomp.stan"

skip_if_stan_unchanged(c(
  target,
  "functions/observation_likelihood_reduce.stan",
  "functions/pointwise_log_lik.stan"
))

model_censored <- sprintf(
  "
functions {
  #include %s
  #include functions/observation_likelihood_reduce.stan
  #include functions/pointwise_log_lik.stan
}
data {
  int N;
  array[N] int y;
  array[N] int n;
  vector[N] p;
}
transformed data {
  array[N] int groups = binomial_lcdf_groups(y, n);
  array[4] int group_sizes = binomial_lcdf_group_sizes(groups);
  array[group_sizes[1]] int idx_exact =
    binomial_lcdf_group_idx(groups, 1, group_sizes[1]);
  array[group_sizes[2]] int idx_approx =
    binomial_lcdf_group_idx(groups, 2, group_sizes[2]);
  matrix[size(idx_approx), 4] cp_approx =
    camp_paulson_precomp(y, n, idx_approx);
  array[group_sizes[3]] int idx_y0 =
    binomial_lcdf_group_idx(groups, 3, group_sizes[3]);
  array[group_sizes[4]] int idx_ynm1 =
    binomial_lcdf_group_idx(groups, 4, group_sizes[4]);
  vector[size(idx_y0)] nv_y0 = to_vector(n[idx_y0]);
  vector[size(idx_ynm1)] nv_ynm1 = to_vector(n[idx_ynm1]);
}
parameters {
  real dummy;
}
model {
  dummy ~ normal(0, 1);
}
generated quantities {
  int cutoff = binomial_lcdf_exact_max();
  array[N] int group;
  vector[N] lcdf_scalar;
  for (i in 1:N) {
    group[i] = binomial_lcdf_group(y[i], n[i]);
    lcdf_scalar[i] = binomial_lcdf_stable(y[i], n[i], p[i]);
  }
  real split_total = 0;
  if (size(idx_exact) > 0) {
    split_total += binomial_lcdf(y[idx_exact] | n[idx_exact], p[idx_exact]);
  }
  if (size(idx_approx) > 0) {
    split_total += binomial_lcdf_camp_paulson_precomp(
      cp_approx, p[idx_approx]
    );
  }
  if (size(idx_y0) > 0) {
    split_total += binomial_lcdf_y0(nv_y0, p[idx_y0]);
  }
  if (size(idx_ynm1) > 0) {
    split_total += binomial_lcdf_ynm1(nv_ynm1, p[idx_ynm1]);
  }
}
",
  target
) |>
  compile_stan_harness()

# Gradient harness: one probability parameter shared by all observations
model_censored_grad <- sprintf(
  "
functions {
  #include %s
  #include functions/observation_likelihood_reduce.stan
}
data {
  int N;
  array[N] int y;
  array[N] int n;
}
transformed data {
  array[N] int groups = binomial_lcdf_groups(y, n);
  array[4] int group_sizes = binomial_lcdf_group_sizes(groups);
  array[group_sizes[1]] int idx_exact =
    binomial_lcdf_group_idx(groups, 1, group_sizes[1]);
  array[group_sizes[2]] int idx_approx =
    binomial_lcdf_group_idx(groups, 2, group_sizes[2]);
  matrix[size(idx_approx), 4] cp_approx =
    camp_paulson_precomp(y, n, idx_approx);
  array[group_sizes[3]] int idx_y0 =
    binomial_lcdf_group_idx(groups, 3, group_sizes[3]);
  array[group_sizes[4]] int idx_ynm1 =
    binomial_lcdf_group_idx(groups, 4, group_sizes[4]);
  vector[size(idx_y0)] nv_y0 = to_vector(n[idx_y0]);
  vector[size(idx_ynm1)] nv_ynm1 = to_vector(n[idx_ynm1]);
}
parameters {
  real<lower=0, upper=1> p;
}
model {
  if (size(idx_exact) > 0) {
    target += binomial_lcdf(
      y[idx_exact] | n[idx_exact], rep_vector(p, size(idx_exact))
    );
  }
  if (size(idx_approx) > 0) {
    target += binomial_lcdf_camp_paulson_precomp(
      cp_approx, rep_vector(p, size(idx_approx))
    );
  }
  if (size(idx_y0) > 0) {
    target += binomial_lcdf_y0(nv_y0, rep_vector(p, size(idx_y0)));
  }
  if (size(idx_ynm1) > 0) {
    target += binomial_lcdf_ynm1(nv_ynm1, rep_vector(p, size(idx_ynm1)));
  }
}
",
  target
) |>
  compile_stan_harness()

model_mixed_partial <- "
functions {
  #include functions/observation_likelihood_reduce.stan
}
data {
  int N;
  int N_weights;
  array[N] int y;
  array[N] int n;
  array[2, N] int obs_map;
  vector[N_weights] weighted;
  array[N] int idx;
  int complement;
}
parameters {
  real dummy;
}
model {
  dummy ~ normal(0, 1);
}
generated quantities {
  vector[N] p_mix = mixture_probs(idx, obs_map, weighted, 0);
  real partial = mixed_censored_partial_sum(
    idx, 1, N, y, n, obs_map, weighted, complement
  );
}
" |>
  compile_stan_harness()

r_camp_paulson <- function(y, n, p) {
  a <- 1 / (9 * (n - y))
  b <- 1 / (9 * (y + 1))
  r <- ((y + 1) * (1 - p) / ((n - y) * p))^(1 / 3)
  stats::pnorm(((1 - b) * r - (1 - a)) / sqrt(b * r^2 + a), log.p = TRUE)
}

censored_case <- function() {
  n <- c(10L, 200L, 1500L, 1501L, 5000L, 60000L, 2000L, 2000L)
  p <- c(0.6, 0.9, 0.95, 0.95, 0.97, 0.92, 0.05, 0.999999)
  # mostly near/above the mean, plus y == 0 (3), y == n - 1 (4)
  y <- as.integer(c(7, 185, 1430, 1430, 4870, 55300, 0, 1999))
  list(N = length(n), y = y, n = n, p = p)
}

test_that("observations are grouped by the sample-size cutoff and endpoints", {
  dat <- censored_case()
  res <- run_stan_harness(model_censored, data = dat, c("cutoff", "group"))
  expect_equal(res$cutoff, 1500L)
  # Group codes are 1 (exact), 2 (Camp-Paulson), 3 (zero), 4 (n - 1)
  expect_equal(res$group, c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 4L))
})

test_that("binomial_lcdf_group rejects uninformative y >= n observations", {
  dat <- list(N = 2L, y = c(10L, 40L), n = c(20L, 40L), p = c(0.5, 0.8))
  expect_error(
    run_stan_harness(model_censored, data = dat, "group"),
    "Uninformative censored observation"
  )
})

test_that("exact group and endpoint groups match R's binomial CDF", {
  dat <- censored_case()
  res <- run_stan_harness(model_censored, data = dat, c("group", "lcdf_scalar"))
  exact <- res$group == 1L
  expect_equal(
    res$lcdf_scalar[exact],
    stats::pbinom(dat$y[exact], dat$n[exact], dat$p[exact], log.p = TRUE),
    tolerance = 1e-8
  )
  # endpoint groups y == 0 (3) and y == n - 1 (4) are exact
  endpoints <- res$group %in% c(3L, 4L)
  expect_equal(
    res$lcdf_scalar[endpoints],
    stats::pbinom(
      dat$y[endpoints],
      dat$n[endpoints],
      dat$p[endpoints],
      log.p = TRUE
    ),
    tolerance = 1e-8
  )
})

test_that("approximate group matches Camp-Paulson and is close to exact", {
  dat <- censored_case()
  res <- run_stan_harness(model_censored, data = dat, c("group", "lcdf_scalar"))
  approx <- res$group == 2L
  expect_equal(
    res$lcdf_scalar[approx],
    r_camp_paulson(dat$y[approx], dat$n[approx], dat$p[approx]),
    tolerance = 1e-10
  )
  # near the bulk of the distribution the approximation is accurate
  exact_ref <- stats::pbinom(
    dat$y[approx],
    dat$n[approx],
    dat$p[approx],
    log.p = TRUE
  )
  expect_lt(max(abs(res$lcdf_scalar[approx] - exact_ref)), 1e-3)
})

test_that("vectorized split total equals the sum of scalar evaluations", {
  dat <- censored_case()
  res <- run_stan_harness(
    model_censored,
    data = dat,
    c("lcdf_scalar", "split_total")
  )
  expect_equal(res$split_total, sum(res$lcdf_scalar), tolerance = 1e-10)
})

test_that("gradients are finite at large sample sizes and endpoints", {
  n <- c(50L, 1500L, 1501L, 2500L, 5000L, 20000L, 100000L, 2000L, 2000L)
  dat <- list(
    N = length(n),
    n = n,
    y = c(as.integer(floor(n[1:7] * 0.93)), 0L, 1999L)
  )
  fit <- run_stan_harness(
    model_censored_grad,
    data = dat,
    pars = NULL,
    return_fit = TRUE
  )
  for (p in c(0.85, 0.9, 0.95, 0.99)) {
    up <- rstan::unconstrain_pars(fit, list(p = p))
    grad <- rstan::grad_log_prob(fit, up, adjust_transform = FALSE)
    expect_true(all(is.finite(grad)), info = paste("p =", p))
  }
})

test_that("mixed partial sums mixture probabilities and handles right-censoring", {
  dat <- list(
    N = 2L,
    N_weights = 4L,
    y = c(30L, 8L),
    n = c(40L, 40L),
    obs_map = matrix(c(1L, 2L, 3L, 2L), nrow = 2L),
    weighted = c(0.3, 0.45, 0.6, 0.25),
    idx = 1:2
  )
  p_mix <- c(0.75, 0.85)

  left <- run_stan_harness(
    model_mixed_partial,
    data = c(dat, complement = 0L),
    c("p_mix", "partial")
  )
  expect_equal(left$p_mix, p_mix, tolerance = 1e-12)
  expect_equal(
    left$partial,
    sum(stats::pbinom(dat$y, dat$n, p_mix, log.p = TRUE)),
    tolerance = 1e-8
  )

  # right-censored streams pass failures and evaluate at 1 - p
  right <- run_stan_harness(
    model_mixed_partial,
    data = c(dat, complement = 1L),
    "partial"
  )
  expect_equal(
    right,
    sum(stats::pbinom(dat$y, dat$n, 1 - p_mix, log.p = TRUE)),
    tolerance = 1e-8
  )
})

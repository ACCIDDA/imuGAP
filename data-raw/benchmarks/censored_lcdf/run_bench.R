suppressMessages(library(rstan))
sm <- readRDS("models.rds")
G <- 50L

make_data <- function(N, frac_large, seed) {
  set.seed(seed)
  g <- sample.int(G, N, replace = TRUE)
  p_true <- plogis(rnorm(G, qlogis(0.92), 0.6))
  large <- runif(N) < frac_large
  n <- ifelse(
    large,
    round(exp(runif(N, log(2000), log(60000)))), # county/state aggregates
    pmin(1499, pmax(5, round(rlnorm(N, log(75), 0.8)))) # school-sized
  )
  n <- as.integer(n)
  # left-censored: observed count is an upper bound (reported coverage overstates truth)
  y <- as.integer(pmin(n, rbinom(N, n, pmin(0.999, p_true[g] + 0.02))))
  list(N = N, G = G, y = y, n = n, g = g)
}
split_data <- function(d) {
  s <- d$n < 1500L
  list(
    G = d$G,
    N_s = sum(s),
    y_s = array(d$y[s]),
    n_s = array(d$n[s]),
    g_s = array(d$g[s]),
    N_l = sum(!s),
    y_l = array(d$y[!s]),
    n_l = array(d$n[!s]),
    g_l = array(d$g[!s])
  )
}

time_grad <- function(model, data, theta, reps = 400L, rounds = 7L) {
  fit <- suppressMessages(suppressWarnings(sampling(
    model,
    data = data,
    chains = 0
  )))
  up <- unconstrain_pars(fit, list(theta = theta))
  lp <- log_prob(fit, up, adjust_transform = FALSE)
  gr <- grad_log_prob(fit, up, adjust_transform = FALSE)
  times <- replicate(rounds, {
    t0 <- proc.time()[["elapsed"]]
    for (r in seq_len(reps)) {
      grad_log_prob(fit, up, adjust_transform = FALSE)
    }
    (proc.time()[["elapsed"]] - t0) / reps * 1e6
  })
  list(lp = lp, grad = as.vector(gr), us = median(times))
}

scenarios <- list(
  "N=2000, all school-sized" = list(N = 2000L, frac = 0, seed = 1),
  "N=2000, 5% large n" = list(N = 2000L, frac = 0.05, seed = 2),
  "N=10000, 5% large n" = list(N = 10000L, frac = 0.05, seed = 3),
  "N=2000, 30% large n" = list(N = 2000L, frac = 0.30, seed = 4)
)

theta <- rnorm(G, qlogis(0.9), 0.5)
out <- list()
for (nm in names(scenarios)) {
  sc <- scenarios[[nm]]
  d <- make_data(sc$N, sc$frac, sc$seed)
  res <- list(
    v1_loop = time_grad(sm$v1_loop, d, theta),
    v2_stan_split = time_grad(sm$v2_stan_split, d, theta),
    v3_r_split = time_grad(sm$v3_r_split, split_data(d), theta)
  )
  if (sc$frac == 0) {
    res$v0_vectorized_exact <- time_grad(sm$v0_vectorized_exact, d, theta)
  }
  ref <- res$v1_loop
  for (v in names(res)) {
    out[[length(out) + 1L]] <- data.frame(
      scenario = nm,
      version = v,
      n_large = sum(d$n >= 1500),
      us_per_grad = round(res[[v]]$us, 1),
      rel_to_v1 = round(res[[v]]$us / ref$us, 2),
      max_abs_lp_diff = signif(abs(res[[v]]$lp - ref$lp), 3),
      max_abs_grad_diff = signif(max(abs(res[[v]]$grad - ref$grad)), 3),
      grad_finite = all(is.finite(res[[v]]$grad))
    )
  }
  message("done: ", nm)
}
tab <- do.call(rbind, out)
print(tab, row.names = FALSE)
saveRDS(tab, "bench_results.rds")

# R-call overhead floor: an essentially empty model

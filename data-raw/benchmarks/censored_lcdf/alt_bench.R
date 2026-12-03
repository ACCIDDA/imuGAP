suppressMessages(library(rstan))
sm <- suppressMessages(stan_model("alt.stan", isystem = getwd()))
set.seed(7)
G <- 20L
N <- 200L
g <- sample.int(G, N, TRUE)
n <- as.integer(round(exp(runif(N, log(2000), log(60000)))))
pt <- plogis(rnorm(G, qlogis(0.93), 0.4))
y <- as.integer(pmin(n - 1L, rbinom(N, n, pt[g])))
# evaluate near the data-generating point (where the posterior mass is), +/- small perturbation
theta <- qlogis(pt) + rnorm(G, 0, 0.05)
res <- lapply(1:7, function(w) {
  fit <- suppressMessages(suppressWarnings(sampling(
    sm,
    data = list(N = N, G = G, y = y, n = n, g = g, which = w),
    chains = 0
  )))
  up <- unconstrain_pars(fit, list(theta = theta))
  gr <- grad_log_prob(fit, up, adjust_transform = FALSE)
  tm <- median(replicate(5, {
    t0 <- proc.time()[[3]]
    for (r in 1:100) {
      grad_log_prob(fit, up, adjust_transform = FALSE)
    }
    (proc.time()[[3]] - t0) / 100 * 1e6
  }))
  list(
    lp = log_prob(fit, up, adjust_transform = FALSE),
    grad = as.vector(gr),
    us = tm
  )
})
exact <- sum(pbinom(y, n, plogis(theta[g]), log.p = TRUE))
# exact gradient wrt theta (unconstrained already): finite differences on R's exact lcdf
fx <- function(th) sum(pbinom(y, n, plogis(th[g]), log.p = TRUE))
gex <- sapply(1:G, function(j) {
  h <- 1e-6
  e <- replace(numeric(G), j, h)
  (fx(theta + e) - fx(theta - e)) / (2 * h)
})
tab <- data.frame(
  method = c(
    "normal (CC)",
    "Camp-Paulson (current)",
    "windowed log-sum-exp",
    "logistic (CC)",
    "Poisson",
    "beta_lccdf (exact)",
    "binomial_lcdf (exact)"
  ),
  us_per_grad = sapply(res, `[[`, "us"),
  abs_err_total_lp = signif(sapply(res, function(r) abs(r$lp - exact)), 2),
  rel_err_grad_norm = signif(
    sapply(res, function(r) sqrt(sum((r$grad - gex)^2)) / sqrt(sum(gex^2))),
    2
  ),
  grad_finite = sapply(res, function(r) all(is.finite(r$grad)))
)
tab$rel_cost <- round(tab$us_per_grad / tab$us_per_grad[1], 1)
print(tab, row.names = FALSE)
saveRDS(tab, "alt_bench.rds")

suppressMessages(library(rstan))
sm <- readRDS("models.rds")
d <- list(
  G = 50L,
  N_s = 1L,
  y_s = array(5L),
  n_s = array(10L),
  g_s = array(1L),
  N_l = 0L,
  y_l = integer(0),
  n_l = integer(0),
  g_l = integer(0)
)
fit <- suppressMessages(suppressWarnings(sampling(
  sm$v3_r_split,
  data = d,
  chains = 0
)))
up <- unconstrain_pars(fit, list(theta = rep(2, 50)))
ts <- replicate(7, {
  t0 <- proc.time()[["elapsed"]]
  for (r in 1:2000) {
    grad_log_prob(fit, up, adjust_transform = FALSE)
  }
  (proc.time()[["elapsed"]] - t0) / 2000 * 1e6
})
cat(
  "R call overhead floor (1 observation): ",
  round(median(ts), 1),
  " us per gradient\n"
)

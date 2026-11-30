sm <- suppressMessages(rstan::stan_model("grad_edge.stan"))
res <- list()
for (nn in c(1500, 2000, 2500, 3000, 3500, 4000, 4500)) {
  for (pp in c(0.90, 0.97)) {
    for (z in c(-3, -1, 0, 1, 2)) {
      y <- as.integer(floor(nn * pp + z * sqrt(nn * pp * (1 - pp))))
      fit <- suppressMessages(suppressWarnings(rstan::sampling(
        sm,
        data = list(N = 1, y = array(y), n = array(as.integer(nn)), which = 1),
        chains = 0
      )))
      up <- rstan::unconstrain_pars(fit, list(p = pp))
      g <- rstan::grad_log_prob(fit, up, adjust_transform = FALSE)
      res[[length(res) + 1]] <- data.frame(
        n = nn,
        p = pp,
        z = z,
        grad_finite = is.finite(g[1])
      )
    }
  }
}
tab <- do.call(rbind, res)
print(aggregate(grad_finite ~ n, tab, function(x) {
  paste0(sum(x), "/", length(x))
}))

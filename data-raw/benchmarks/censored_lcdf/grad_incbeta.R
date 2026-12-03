sm <- suppressMessages(rstan::stan_model("grad_incbeta.stan"))
res <- list()
for (nn in c(200, 1500, 2500, 5000, 20000, 100000, 1e6)) {
  for (pp in c(0.9, 0.97)) {
    for (z in c(-6, -3, -1, 0, 1, 2, 4)) {
      y <- as.integer(floor(nn * pp + z * sqrt(nn * pp * (1 - pp))))
      if (y >= nn || y < 0) {
        next
      }
      out <- sapply(1:2, function(w) {
        fit <- suppressMessages(suppressWarnings(rstan::sampling(
          sm,
          data = list(
            N = 1,
            y = array(y),
            n = array(as.integer(nn)),
            which = w
          ),
          chains = 0
        )))
        up <- rstan::unconstrain_pars(fit, list(p = pp))
        c(
          rstan::log_prob(fit, up, adjust_transform = FALSE),
          rstan::grad_log_prob(fit, up, adjust_transform = FALSE)[1]
        )
      })
      ex <- pbinom(y, nn, pp, log.p = TRUE)
      h <- 1e-7
      gex <- (pbinom(y, nn, pp + h, log.p = TRUE) -
        pbinom(y, nn, pp - h, log.p = TRUE)) /
        (2 * h) *
        pp *
        (1 - pp)
      res[[length(res) + 1]] <- data.frame(
        n = nn,
        p = pp,
        z = z,
        exact = ex,
        lcdf_err = abs(out[1, 1] - ex),
        lcdf_grad_ok = is.finite(out[2, 1]),
        incbeta_err = abs(out[1, 2] - ex),
        incbeta_grad_relerr = abs(out[2, 2] - gex) / abs(gex)
      )
    }
  }
}
tab <- do.call(rbind, res)
print(tab, row.names = FALSE, digits = 3)
saveRDS(tab, "grad_incbeta.rds")

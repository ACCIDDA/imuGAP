# Accuracy of the continuity-corrected normal approximation vs exact log binomial CDF
# (R's pbinom is exact), and of its derivative in p (central finite differences).
approx_lcdf <- function(y, n, p) {
  pnorm((y + 0.5 - n * p) / sqrt(n * p * (1 - p)), log.p = TRUE)
}
exact_lcdf <- function(y, n, p) pbinom(y, n, p, log.p = TRUE)
dp <- function(f, y, n, p, h = 1e-7) (f(y, n, p + h) - f(y, n, p - h)) / (2 * h)
rows <- list()
for (n in c(1500, 5000, 20000)) {
  for (p in c(0.90, 0.97)) {
    for (z in c(-3, -2, -1, 0, 1, 2)) {
      y <- floor(n * p + z * sqrt(n * p * (1 - p)))
      if (y >= n) {
        next
      }
      le <- exact_lcdf(y, n, p)
      la <- approx_lcdf(y, n, p)
      ge <- dp(exact_lcdf, y, n, p)
      ga <- dp(approx_lcdf, y, n, p)
      rows[[length(rows) + 1]] <- data.frame(
        n = n,
        p = p,
        z_obs = z,
        exact_lcdf = round(le, 4),
        abs_err_lcdf = signif(abs(la - le), 2),
        rel_err_grad = signif(abs(ga - ge) / abs(ge), 2)
      )
    }
  }
}
tab <- do.call(rbind, rows)
print(tab, row.names = FALSE)
saveRDS(tab, "accuracy.rds")

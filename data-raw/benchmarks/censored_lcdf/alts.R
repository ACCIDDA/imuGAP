# Candidate large-n approximations to log P(Y <= y), Y ~ Binomial(n, p); exact = pbinom
normal_cc <- function(y, n, p) {
  pnorm((y + 0.5 - n * p) / sqrt(n * p * (1 - p)), log.p = TRUE)
}
camp_paulson <- function(y, n, p) {
  # Camp-Paulson (1951): cube-root (Wilson-Hilferty-type) transform of the F/beta link
  a <- 1 / (9 * (n - y))
  b <- 1 / (9 * (y + 1))
  r <- ((y + 1) * (1 - p) / ((n - y) * p))^(1 / 3)
  pnorm(((1 - b) * r - (1 - a)) / sqrt(b * r^2 + a), log.p = TRUE)
}
edgeworth <- function(y, n, p) {
  # one-term skewness (Edgeworth) correction to the continuity-corrected normal
  s <- sqrt(n * p * (1 - p))
  z <- (y + 0.5 - n * p) / s
  g <- (1 - 2 * p) / s
  F <- pnorm(z) - dnorm(z) * g / 6 * (z^2 - 1)
  ifelse(F > 0, log(F), NA_real_)
}
window_lse <- function(y, n, p, k_sd = 10) {
  # truncated log-sum-exp of the pmf over [y - k_sd * sd, y]; exact up to truncation
  s <- sqrt(n * p * (1 - p))
  lo <- max(0, floor(min(y, n * p) - k_sd * s))
  ks <- lo:y
  lp <- dbinom(ks, n, p, log = TRUE)
  m <- max(lp)
  m + log(sum(exp(lp - m)))
}
logistic_cc <- function(y, n, p) {
  # moment-matched logistic surrogate with continuity correction
  s <- (sqrt(3) / pi) * sqrt(n * p * (1 - p))
  plogis(y + 0.5, location = n * p, scale = s, log.p = TRUE)
}
poisson_approx <- function(y, n, p) {
  # Poisson approximation (intended for small p / rare events)
  ppois(y, n * p, log.p = TRUE)
}
beta_lccdf_exact <- function(y, n, p) {
  # Exact beta identity: P(Bin(n, p) <= y) = P(Beta(y + 1, n - y) >= p)
  pbeta(p, y + 1, n - y, lower.tail = FALSE, log.p = TRUE)
}
grid <- expand.grid(
  n = c(1501, 5000, 20000),
  p = c(0.90, 0.97),
  z = c(-4, -3, -2, -1, 0, 1, 2, 3)
)
grid$y <- with(grid, floor(n * p + z * sqrt(n * p * (1 - p))))
grid$exact <- with(grid, pbinom(y, n, p, log.p = TRUE))
err <- function(f) {
  mapply(
    function(y, n, p, e) abs(f(y, n, p) - e),
    grid$y,
    grid$n,
    grid$p,
    grid$exact
  )
}
grid$normal_cc <- err(normal_cc)
grid$camp_paulson <- err(camp_paulson)
grid$edgeworth <- err(edgeworth)
grid$window_lse <- err(window_lse)
grid$logistic_cc <- err(logistic_cc)
grid$poisson <- err(poisson_approx)
grid$beta_lccdf <- err(beta_lccdf_exact)
grid$window_terms <- with(
  grid,
  mapply(
    function(y, n, p) {
      s <- sqrt(n * p * (1 - p))
      y - max(0, floor(min(y, n * p) - 10 * s)) + 1
    },
    y,
    n,
    p
  )
)
saveRDS(grid, "alts.rds")
summ <- aggregate(
  cbind(
    normal_cc,
    camp_paulson,
    edgeworth,
    window_lse,
    logistic_cc,
    poisson,
    beta_lccdf
  ) ~ z,
  grid,
  function(x) signif(max(x), 2),
  na.action = na.pass
)
print(summ, row.names = FALSE)
cat(
  "edgeworth invalid (F<=0) cases:",
  sum(is.na(grid$edgeworth)),
  "of",
  nrow(grid),
  "\n"
)
cat("window terms (min/max):", range(grid$window_terms), "\n")

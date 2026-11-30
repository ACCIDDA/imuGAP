suppressMessages(library(rstan))
set.seed(178)
mods <- c("v0_vectorized_exact", "v1_loop", "v2_stan_split", "v3_r_split")
sm <- lapply(setNames(mods, mods), function(m) {
  t0 <- Sys.time()
  x <- suppressMessages(stan_model(paste0(m, ".stan"), isystem = getwd()))
  message(
    m,
    " compiled in ",
    round(difftime(Sys.time(), t0, units = "secs")),
    "s"
  )
  x
})
saveRDS(sm, "models.rds")

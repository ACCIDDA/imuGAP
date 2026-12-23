test_that("sampling and predict work correctly with simulated data", {
  data("locations_sim", package = "imuGAP")
  data("observations_sim", package = "imuGAP")
  data("populations_sim", package = "imuGAP")

  # Run estimation mode with minimal iterations for speed
  # Since the package has compiled Stan models, this should be fast.
  st_opts <- stan_options(chains = 1, iter = 10, warmup = 5, refresh = 0)
  imugap_opts <- imugap_options(df = 5, dose_schedule = c(1, 4))

  fit <- suppressWarnings(imuGAP::sampling(
    observations = observations_sim,
    populations = populations_sim,
    locations = locations_sim,
    imugap_opts = imugap_opts,
    stan_opts = st_opts
  ))

  expect_s3_class(fit, "imugap_fit")
  expect_s4_class(fit$raw_fit, "stanfit")

  # Verify transformed parameters: raw_phi_root is retained, phi is local to model
  fit_pars <- fit$raw_fit@model_pars
  expect_true("raw_phi_root" %in% fit_pars)
  expect_false("phi" %in% fit_pars)

  # Run prediction
  clean_pops <- data.table::copy(populations_sim)
  clean_pops$weight <- 1.0
  clean_pops <- clean_pops[!duplicated(clean_pops$obs_id), ]

  pred <- predict(
    fit,
    clean_pops
  )

  expect_s3_class(pred, "imugap_predict")
  expect_true(is.array(pred$draws))
  expect_s3_class(pred$target, "data.table")

  chains <- if (!is.null(st_opts$chains)) st_opts$chains else 4L
  iter <- if (!is.null(st_opts$iter)) st_opts$iter else 2000L
  warmup <- if (!is.null(st_opts$warmup)) st_opts$warmup else (iter %/% 2L)
  n_obs <- length(unique(clean_pops$obs_id))

  dims <- dim(pred$draws)
  expect_equal(length(dims), 3L)
  expect_equal(dims[1], (iter - warmup) * chains)
  expect_equal(dims[2], 1L)
  expect_equal(dims[3], n_obs)

  # Check value range of draws
  expect_true(all(pred$draws >= 0 & pred$draws <= 1))

  # Test summary method
  sum_df <- summary(pred)
  expect_s3_class(sum_df, "data.table")
  expect_true(all(c("mean", "q2_5", "q50", "q97_5") %in% names(sum_df)))
  expect_equal(nrow(sum_df), n_obs)
  expect_true(all(sum_df$mean >= 0 & sum_df$mean <= 1))

  # Test summary method with custom quantiles
  sum_df2 <- summary(pred, probs = c(0.1, 0.9))
  expect_s3_class(sum_df2, "data.table")
  expect_true(all(c("mean", "q10", "q90") %in% names(sum_df2)))
  expect_equal(nrow(sum_df2), n_obs)
})

test_that("predict throws informative compatibility errors", {
  data("locations_sim", package = "imuGAP")
  data("observations_sim", package = "imuGAP")
  data("populations_sim", package = "imuGAP")

  st_opts <- stan_options(chains = 1, iter = 10, warmup = 5, refresh = 0)
  imugap_opts <- imugap_options(df = 5, dose_schedule = c(1, 4))

  fit <- suppressWarnings(imuGAP::sampling(
    observations = observations_sim,
    populations = populations_sim,
    locations = locations_sim,
    imugap_opts = imugap_opts,
    stan_opts = st_opts
  ))

  clean_pops <- data.table::copy(populations_sim)
  clean_pops$weight <- 1.0
  clean_pops <- clean_pops[!duplicated(clean_pops$obs_id), ]

  # Test wrong class of object
  expect_error(
    predict("not_a_fit", clean_pops),
    "no applicable method for 'predict'"
  )

  # Test location mismatch
  bad_loc_pops <- data.table::copy(clean_pops)
  bad_loc_pops$loc_id[1] <- "unknown_loc"
  expect_error(
    predict(fit, bad_loc_pops),
    "loc_id.*must all exist in `fit\\$locations`"
  )

  # Test dose bounds mismatch
  bad_dose_pops <- data.table::copy(clean_pops)
  bad_dose_pops$dose[1] <- 99L
  expect_error(
    predict(fit, bad_dose_pops),
    "dose.*must contain values between 1 and"
  )

  # Test age bounds mismatch
  bad_age_pops <- data.table::copy(clean_pops)
  bad_age_pops$age[1] <- 99L
  expect_error(
    predict(fit, bad_age_pops),
    "age.*must contain values between 1 and"
  )

  # Test cohort bounds mismatch
  bad_cohort_pops <- data.table::copy(clean_pops)
  bad_cohort_pops$cohort[1] <- 99L
  expect_error(
    predict(fit, bad_cohort_pops),
    "cohort.*must contain values between 1 and"
  )
})

test_that("subset.imugap_predict subsets draws and metadata correctly", {
  data("fit_sim", package = "imuGAP")
  sim_target <- make_sim_target()
  predict_sim <- suppressWarnings(
    predict(fit_sim, target = sim_target, posterior_size = 100)
  )

  # Original dimensions: 25 iterations, 4 chains, one variable per target row
  orig_dims <- dim(predict_sim$draws)
  expect_equal(orig_dims[1], 25)
  expect_equal(orig_dims[2], 4)
  expect_equal(orig_dims[3], nrow(sim_target))

  # Check subsetting by metadata expression
  pred_sub1 <- subset(predict_sim, dose == 2)
  expect_s3_class(pred_sub1, "imugap_predict")
  expect_equal(dim(pred_sub1$draws)[1], 25)
  expect_equal(dim(pred_sub1$draws)[2], 4)
  expect_equal(dim(pred_sub1$draws)[3], sum(predict_sim$target$dose == 2))
  expect_equal(nrow(pred_sub1$target), sum(predict_sim$target$dose == 2))
  expect_true(all(pred_sub1$target$dose == 2))

  # Check subsetting by iteration
  pred_sub2 <- subset(predict_sim, iteration = 1:10)
  expect_equal(dim(pred_sub2$draws)[1], 10)
  expect_equal(dim(pred_sub2$draws)[2], 4)
  expect_equal(dim(pred_sub2$draws)[3], nrow(sim_target))

  # Check subsetting by chain
  pred_sub3 <- subset(predict_sim, chain = 1)
  expect_equal(dim(pred_sub3$draws)[1], 25)
  expect_equal(dim(pred_sub3$draws)[2], 1)
  expect_equal(dim(pred_sub3$draws)[3], nrow(sim_target))

  # Check subsetting by both metadata and iterations/chains
  pred_sub4 <- subset(predict_sim, dose == 2, iteration = 1:5, chain = 1)
  expect_equal(dim(pred_sub4$draws)[1], 5)
  expect_equal(dim(pred_sub4$draws)[2], 1)
  expect_equal(dim(pred_sub4$draws)[3], sum(predict_sim$target$dose == 2))
  expect_equal(nrow(pred_sub4$target), sum(predict_sim$target$dose == 2))
})

test_that("as.data.frame.imugap_predict works correctly", {
  data("fit_sim", package = "imuGAP")
  sim_target <- make_sim_target()
  predict_sim <- suppressWarnings(
    predict(fit_sim, target = sim_target, posterior_size = 100)
  )

  # Full object
  df_full <- as.data.frame(predict_sim)
  expect_s3_class(df_full, "data.table")
  expect_s3_class(df_full, "data.frame")

  dims <- dim(predict_sim$draws)
  dim_i <- dims[1]
  dim_c <- dims[2]
  dim_v <- dims[3]
  expected_rows <- dim_i * dim_c * dim_v

  expect_equal(nrow(df_full), expected_rows)
  expect_true(all(c("iteration", "chain", "coverage") %in% colnames(df_full)))

  # Verify target columns are in df_full
  target_cols <- colnames(predict_sim$target)
  expect_true(all(target_cols %in% colnames(df_full)))

  # Verify values mapping for first few iterations/chains/variables
  expect_equal(df_full$coverage[1], predict_sim$draws[1, 1, 1])
  expect_equal(df_full$coverage[2], predict_sim$draws[2, 1, 1])
  expect_equal(df_full$coverage[dim_i], predict_sim$draws[dim_i, 1, 1])
  # flatten is iter-fastest then chain, so the row after dim_i is chain 2
  expect_equal(df_full$coverage[dim_i + 1], predict_sim$draws[1, 2, 1])

  # Test with a subsetted view
  pred_sub <- subset(predict_sim, dose == 2, iteration = 1:5)
  df_sub <- as.data.frame(pred_sub)

  sub_dims <- dim(pred_sub$draws)
  expected_sub_rows <- prod(sub_dims)

  expect_s3_class(df_sub, "data.table")
  expect_s3_class(df_sub, "data.frame")
  expect_equal(nrow(df_sub), expected_sub_rows)
  expect_true(all(df_sub$dose == 2))
  expect_true(all(df_sub$iteration %in% 1:5))
  expect_equal(df_sub$coverage[1], pred_sub$draws[1, 1, 1])
  expect_equal(df_sub$coverage[5], pred_sub$draws[5, 1, 1])
  # iter-fastest then chain: row 6 is chain 2, iteration 1
  expect_equal(df_sub$coverage[6], pred_sub$draws[1, 2, 1])
})

test_that("predict and log_lik explain a fit whose Stan model no longer exists", {
  data("fit_sim", package = "imuGAP")
  data("locations_sim", package = "imuGAP")
  old_fit <- fit_sim
  old_fit$settings$model_name <- "bspline_static_zero_halley2_logit"
  target <- create_target(
    location = locations_sim$loc_id[1],
    age_min = 5,
    cohort = 12,
    dose = 1
  )
  pattern <- err_pattern(
    ERR_FIT_MODEL_UNAVAILABLE,
    model_name = old_fit$settings$model_name
  )

  expect_error(
    suppressWarnings(predict(old_fit, target, posterior_size = 8)),
    pattern
  )
  expect_error(
    suppressWarnings(log_lik.imugap_fit(old_fit, posterior_size = 8)),
    pattern
  )
})

test_that("predict respects posterior_size", {
  data("fit_sim", package = "imuGAP")
  sim_target <- make_sim_target()

  # 40 draws across 4 chains keeps 10 from the end of each chain, preserving the
  # chain dimension.
  pred <- suppressWarnings(predict(
    fit_sim,
    target = sim_target,
    posterior_size = 40
  ))
  expect_equal(dim(pred$draws)[1], 10)
  expect_equal(dim(pred$draws)[2], 4)
  expect_equal(dim(pred$draws)[3], nrow(sim_target))
  expect_true(all(is.finite(pred$draws)))
  expect_true(all(pred$draws >= -1e-9 & pred$draws <= 1 + 1e-9))
})

# A cmdstanr fit returns a CmdStanMCMC; predict() supports both rstan and
# cmdstanr backends via flexstanr::backend_generate_quantities.
test_that("predict() accommodates cmdstanr (CmdStanMCMC) fits", {
  data("fit_sim", package = "imuGAP")
  sim_target <- make_sim_target()

  # Create a fit with CmdStanMCMC raw_fit
  cmdstan_fit <- fit_sim
  cmdstan_fit$raw_fit <- structure(list(), class = "CmdStanMCMC")

  # Mock backend_draws_array and backend_generate_quantities
  fake_draws <- array(rnorm(10 * 2 * 5), dim = c(10, 2, 5))
  fake_p_obs <- matrix(0.8, nrow = 20, ncol = nrow(sim_target))

  testthat::with_mocked_bindings(
    {
      preds <- predict(cmdstan_fit, target = sim_target)
      expect_s3_class(preds, "imugap_predict")
      expect_equal(dim(preds$draws), c(10, 2, nrow(sim_target)))
    },
    backend_draws_array = function(raw_fit) fake_draws,
    backend_generate_quantities = function(
      raw_fit,
      data,
      draws_mat,
      pars,
      model_name = NULL,
      package = NULL
    ) {
      expect_equal(model_name, fit_sim$settings$model_name)
      fake_p_obs
    },
    .package = "imuGAP"
  )
})

test_that("predict S3 methods validate input classes and arguments", {
  data("fit_sim", package = "imuGAP")
  sim_target <- make_sim_target()
  predict_sim <- suppressWarnings(
    predict(fit_sim, target = sim_target, posterior_size = 100)
  )

  # 1. predict.imugap_fit class check
  expect_error(
    predict.imugap_fit("not_a_fit", target = data.frame()),
    "`object` must be an object of class 'imugap_fit'"
  )

  # 2. subset.imugap_predict class check
  expect_error(
    subset.imugap_predict("not_a_predict", dose == 2),
    "`x` must be an object of class 'imugap_predict'"
  )

  # 3. subset.imugap_predict logical expression check
  expect_error(
    subset(predict_sim, subset = 123),
    "`subset` must be a logical vector"
  )

  # 4. as.data.frame.imugap_predict class check
  expect_error(
    as.data.frame.imugap_predict("not_a_predict"),
    "`x` must be an object of class 'imugap_predict'"
  )
})

test_that("predict reports observations as age groups", {
  skip_if_not_installed("rstan")
  data("fit_sim", package = "imuGAP")

  target <- create_target(
    location = "State",
    age_min = 2:4,
    cohort = 12,
    dose = c(1, 2),
    mode = "snapshot"
  )
  preds <- suppressWarnings(predict(
    fit_sim,
    target = target,
    posterior_size = 20
  ))

  expect_equal(
    names(preds$target),
    c("obs_c_id", "loc_id", "age_min", "age_max", "cohort", "dose")
  )
  expect_equal(preds$target$obs_c_id, seq_len(nrow(target)))
  # single-year ranges are half-open: [age, age + 1)
  expect_equal(
    preds$target$age_max - preds$target$age_min,
    rep(1, nrow(target))
  )
  expect_equal(preds$target$age_min, target$age)
  expect_equal(dim(preds$draws)[3], nrow(target))

  smry <- summary(preds)
  expect_true(all(c("age_min", "age_max", "mean") %in% names(smry)))
  expect_false("age" %in% names(smry))
})

test_that("predict combines the populations of an age group by weight", {
  skip_if_not_installed("rstan")
  data("fit_sim", package = "imuGAP")
  predict_quiet <- function(target) {
    suppressWarnings(predict(fit_sim, target = target, posterior_size = 20))
  }

  # one observation spanning ages 5 to 10 (the range [5, 11)), cohort of age 10 is 12
  group <- suppressMessages(create_target(
    location = "State",
    age_min = 5,
    age_max = 11,
    cohort = 12,
    dose = 2
  ))
  pred_group <- predict_quiet(group)
  expect_equal(dim(pred_group$draws)[3], 1L)
  expect_equal(pred_group$target$age_min, 5)
  expect_equal(pred_group$target$age_max, 11)
  expect_equal(pred_group$target$cohort, 12)

  # equal weights: the draw-by-draw mean of the single-year predictions
  singles <- group[, list(loc_id, age, cohort, dose)]
  pred_singles <- predict_quiet(singles)
  expect_equal(dim(pred_singles$draws)[3], 6L)
  expect_equal(
    obs_draws(pred_group),
    apply(pred_singles$draws, c(1L, 2L), mean)
  )

  # explicit weights: the weighted mean
  w <- c(0.1, 0.1, 0.2, 0.2, 0.2, 0.2)
  weighted <- data.table::copy(singles)
  weighted[, `:=`(weight = w, obs_id = "group")]
  pred_weighted <- predict_quiet(weighted)
  expect_equal(dim(pred_weighted$draws)[3], 1L)
  expect_equal(pred_weighted$target$obs_id, "group")
  expect_equal(
    obs_draws(pred_weighted),
    apply(pred_singles$draws, c(1L, 2L), function(x) sum(x * w))
  )
})

test_that("predict returns mixed and single-population observations in target order", {
  skip_if_not_installed("rstan")
  data("fit_sim", package = "imuGAP")
  predict_quiet <- function(target) {
    suppressWarnings(predict(fit_sim, target = target, posterior_size = 20))
  }

  # single-population observations interleaved with an age group
  rows <- data.table::data.table(
    loc_id = c("State", "State", "State", "State", "State"),
    age = c(3L, 5L, 6L, 11L, 12L),
    cohort = c(12L, 12L, 11L, 12L, 11L),
    dose = 2L,
    weight = c(1, 0.5, 0.5, 1, 1),
    obs_id = c("a", "grp", "grp", "b", "c")
  )
  pred <- predict_quiet(rows)

  expect_equal(pred$target$obs_id, c("a", "grp", "b", "c"))
  expect_equal(pred$target$age_min, c(3L, 5L, 11L, 12L))
  expect_equal(pred$target$age_max, c(4L, 7L, 12L, 13L))
  expect_equal(pred$target$cohort, c(12L, 11L, 12L, 11L))

  # each observation matches its own prediction
  for (id in c("a", "grp", "b", "c")) {
    pred_one <- predict_quiet(rows[obs_id == id])
    k <- which(pred$target$obs_id == id)
    expect_equal(obs_draws(pred, k), obs_draws(pred_one))
  }
})

test_that("predict mode reports every observation stream, censored included, in log_lik order", {
  skip_if_not_installed("rstan")
  data("fit_sim", package = "imuGAP")

  # predict mode on the fit's own data, with its censored streams
  dat <- ensure_layer_qr(fit_sim$data)
  dat$predict_mode <- 1L
  dat$compute_log_lik <- 1L
  draws <- suppressWarnings(subset_draws_tail(as.array(fit_sim$raw_fit), 8L))
  draws_mat <- ensure_draws_parameters(apply(draws, 3L, c), dat)
  model_name <- fit_sim$settings$model_name
  raw_fit <- ensure_current_stanmodel(fit_sim$raw_fit, model_name = model_name)
  run <- function(out) {
    backend_generate_quantities(
      raw_fit,
      dat,
      draws_mat,
      out,
      model_name = model_name
    )
  }
  p <- run("p_obs")
  ll <- run("log_lik")

  n <- unlist(dat[c(
    "n_obs_unmixed_uncensored",
    "n_obs_mixed_uncensored",
    "n_obs_unmixed_right",
    "n_obs_mixed_right",
    "n_obs_unmixed_left",
    "n_obs_mixed_left"
  )])
  expect_gt(n[["n_obs_unmixed_right"]] + n[["n_obs_unmixed_left"]], 0)
  expect_equal(ncol(p), sum(n))

  # each stream's likelihood, recomputed from its `p_obs`
  ends <- cumsum(n)
  cols <- function(k) seq_len(n[[k]]) + ends[[k]] - n[[k]]
  p1 <- p[1L, ]
  ll1 <- unname(ll[1L, ])
  expect_equal(
    ll1[cols(1L)],
    dbinom(
      dat$y_obs_unmixed_uncensored,
      dat$y_smp_unmixed_uncensored,
      p1[cols(1L)],
      log = TRUE
    ),
    ignore_attr = TRUE,
    tolerance = 1e-6
  )
  expect_equal(
    ll1[cols(3L)],
    pbinom(
      dat$y_smp_unmixed_right - dat$y_obs_unmixed_right,
      dat$y_smp_unmixed_right,
      1 - p1[cols(3L)],
      log.p = TRUE
    ),
    ignore_attr = TRUE,
    tolerance = 1e-2
  )
  expect_equal(
    ll1[cols(5L)],
    pbinom(
      dat$y_obs_unmixed_left,
      dat$y_smp_unmixed_left,
      p1[cols(5L)],
      log.p = TRUE
    ),
    ignore_attr = TRUE,
    tolerance = 1e-2
  )
})

test_that("predict() requires a target", {
  data("fit_sim", package = "imuGAP")

  expect_error(predict(fit_sim), "\"target\" is missing")
})

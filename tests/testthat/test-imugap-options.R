# Tests for imugap_options()

test_that("imugap_options returns expected structure with defaults", {
  defaults <- imugap_options()
  expect_s3_class(defaults, "imugap_options")
  expect_type(defaults, "list")
  expect_setequal(
    names(defaults),
    c(
      "df",
      "dose_schedule",
      "compute_log_lik",
      "time",
      "offsets",
      "link",
      "model",
      "guesser",
      "guesser_module",
      "guess_type",
      "solver",
      "solver_module",
      "solver_type",
      "is_dispatch"
    )
  )
  expect_equal(defaults$df, 5L)
  expect_equal(defaults$dose_schedule, c(1, 4))
  expect_false(defaults$compute_log_lik)
  expect_equal(defaults$time, "bspline")
  expect_equal(defaults$offsets, "static")
  expect_equal(defaults$link, "auto")
  expect_equal(defaults$model, "auto")
  expect_equal(defaults$guesser, "auto")
  expect_equal(defaults$guesser_module, "dispatch")
  expect_true(is.na(defaults$guess_type))
  expect_equal(defaults$solver, "halley2")
  expect_equal(defaults$solver_module, "halley2")
  expect_equal(defaults$solver_type, 2L)
  expect_true(defaults$is_dispatch)
})

test_that("imugap_options df can be overridden", {
  defaults <- imugap_options()
  override_df <- 10L
  opts <- imugap_options(df = override_df)
  expected <- defaults
  expected$df <- override_df
  expect_equal(opts, expected)
})

test_that("imugap_options dose_schedule can be overridden", {
  defaults <- imugap_options()
  override_sched <- c(2, 5, 7)
  opts <- imugap_options(dose_schedule = override_sched)
  expected <- defaults
  expected$dose_schedule <- override_sched
  expect_equal(opts, expected)
})

test_that("imugap_options errors on unknown link / time / offsets", {
  expect_error(
    imugap_options(time = "unknown_time"),
    "should be"
  )
  expect_error(
    imugap_options(time = "default"),
    "should be"
  )
  expect_error(
    imugap_options(link = "unknown_link"),
    "should be"
  )
  expect_error(
    imugap_options(link = "default"),
    "should be"
  )
  expect_error(
    imugap_options(link = "stateonly"),
    "should be"
  )
  expect_error(
    imugap_options(offsets = "single"),
    "should be"
  )
  expect_error(
    imugap_options(offsets = "default"),
    "should be"
  )
  expect_error(
    imugap_options(offsets = "unknown_offset"),
    "should be"
  )
})

test_that("imugap_options defaults to auto, and accepts logit and probit link options", {
  defaults <- imugap_options()
  expect_equal(defaults$link, "auto")
  expect_equal(defaults$guesser, "auto")
  expect_equal(defaults$model, "auto")
  expect_true(defaults$is_dispatch)

  opts_logit <- imugap_options(link = "logit")
  expect_equal(opts_logit$link, "logit")
  expect_equal(opts_logit$guesser, "taylor2")
  expect_equal(opts_logit$model, "bspline_static_taylor2_halley2_logit")
  expect_false(opts_logit$is_dispatch)

  opts_probit <- imugap_options(link = "probit")
  expect_equal(opts_probit$link, "probit")
  expect_equal(opts_probit$guesser, "pade")
  expect_equal(opts_probit$guess_type, 4L)
  expect_equal(opts_probit$model, "bspline_static_pade_halley2_probit")
  expect_false(opts_probit$is_dispatch)

  expect_error(imugap_options(link = "default"), "should be")
})

test_that("imugap_options accepts numeric whole-number df", {
  defaults <- imugap_options()
  override_df <- 4
  opts <- imugap_options(df = override_df)
  expected <- defaults
  expected$df <- as.integer(override_df)
  expect_equal(opts, expected)
})

test_that("imugap_options rejects invalid df", {
  expect_error(imugap_options(df = -5L), "df")
  expect_error(imugap_options(df = 0L), "df")
  expect_error(imugap_options(df = 5.5), "df")
  expect_error(imugap_options(df = c(5L, 5L)), "df")
  expect_error(imugap_options(df = NA_integer_), "df")
  expect_error(imugap_options(df = "5"), "df")
})

test_that("imugap_options rejects invalid dose_schedule", {
  valid_schedule <- c(1, 4)
  expect_error(
    imugap_options(dose_schedule = -valid_schedule),
    "dose_schedule"
  )
  expect_error(
    imugap_options(dose_schedule = c(0, valid_schedule)),
    "dose_schedule"
  )
  expect_error(
    imugap_options(dose_schedule = c(valid_schedule, NA)),
    "dose_schedule"
  )
  expect_error(
    imugap_options(dose_schedule = numeric(0)),
    "dose_schedule"
  )
  expect_error(
    imugap_options(dose_schedule = as.character(valid_schedule)),
    "dose_schedule"
  )
  expect_error(
    imugap_options(dose_schedule = rev(valid_schedule)),
    "dose_schedule"
  )
  expect_error(
    imugap_options(dose_schedule = c(1.5, 4)),
    "dose_schedule"
  )
})

test_that("imugap_options rejects invalid compute_log_lik", {
  expect_error(
    imugap_options(compute_log_lik = "TRUE"),
    err_pattern(ERR_OPT_COMPUTE_LOG_LIK)
  )
  expect_error(
    imugap_options(compute_log_lik = c(TRUE, FALSE)),
    err_pattern(ERR_OPT_COMPUTE_LOG_LIK)
  )
  expect_error(
    imugap_options(compute_log_lik = NA),
    err_pattern(ERR_OPT_COMPUTE_LOG_LIK)
  )
})

test_that("imugap_options defaults to halley2, and accepts valid solver values", {
  defaults <- imugap_options()
  expect_equal(defaults$solver, "halley2")
  expect_equal(defaults$solver_type, 2L)

  opts_halley2 <- imugap_options(solver = "halley2")
  expect_equal(opts_halley2$solver, "halley2")
  expect_equal(opts_halley2$solver_type, 2L)
  expect_equal(opts_halley2, defaults)

  opts_dir <- imugap_options(solver = "direct")
  expect_equal(opts_dir$solver, "direct")
  expect_equal(opts_dir$solver_type, 1L)

  opts_newton2 <- imugap_options(solver = "newton2")
  expect_equal(opts_newton2$solver, "newton2")
  expect_equal(opts_newton2$solver_type, 3L)

  opts_builtin <- imugap_options(solver = "builtin")
  expect_equal(opts_builtin$solver, "builtin")
  expect_equal(opts_builtin$solver_type, 4L)

  opts_halley10 <- imugap_options(solver = "halley10")
  expect_equal(opts_halley10$solver, "halley10")
  expect_equal(opts_halley10$solver_type, 5L)

  expect_error(imugap_options(solver = "default"), "should be")
})

test_that("imugap_options guesser option maps to guess_type correctly", {
  expect_equal(
    imugap_options(guesser = "auto", link = "logit")$guesser,
    "taylor2"
  )
  expect_equal(
    imugap_options(guesser = "auto", link = "logit")$guess_type,
    2L
  )
  expect_equal(
    imugap_options(guesser = "auto", link = "probit")$guesser,
    "pade"
  )
  expect_equal(
    imugap_options(guesser = "auto", link = "probit")$guess_type,
    4L
  )
  expect_equal(imugap_options(guesser = "auto")$guesser, "auto")
  expect_true(is.na(imugap_options(guesser = "auto")$guess_type))
  expect_equal(imugap_options(guesser = "zero")$guess_type, 1L)
  expect_equal(imugap_options(guesser = "taylor2")$guess_type, 2L)
  expect_equal(imugap_options(guesser = "taylor4")$guess_type, 3L)
  expect_equal(imugap_options(guesser = "pade", link = "probit")$guess_type, 4L)
  expect_equal(imugap_options(guesser = "asymptotic")$guess_type, 5L)
  expect_equal(imugap_options(guesser = "conditioned")$guess_type, 6L)
})

test_that("imugap_options rejects invalid guesser values and incompatible links", {
  expect_error(imugap_options(guesser = "unknown_guesser"), "should be")
  expect_error(
    imugap_options(guesser = "pade", link = "logit"),
    err_pattern(ERR_OPT_GUESSER_LINK, guesser = "pade", link = "logit")
  )
  expect_error(
    imugap_options(guesser = 0L),
    "must be NULL or a character vector"
  )
})

test_that("imugap_options rejects invalid solver values", {
  expect_error(imugap_options(solver = "unknown_solver"), "should be")
  expect_error(
    imugap_options(solver = 0L),
    "must be NULL or a character vector"
  )
  expect_error(
    imugap_options(solver = 2L),
    "must be NULL or a character vector"
  )
  expect_error(
    imugap_options(solver = 6L),
    "must be NULL or a character vector"
  )
  expect_error(
    imugap_options(solver = 2.5),
    "must be NULL or a character vector"
  )
  expect_error(
    imugap_options(solver = c("halley2", "direct")),
    "must be of length 1"
  )
})

test_that("resolve_model_name resolves model specs and components", {
  res_def <- resolve_model_name(
    time = "bspline",
    offsets = "static",
    solver = "halley2",
    link = "logit",
    guesser = "auto"
  )
  expect_equal(res_def$model_name, "bspline_static_taylor2_halley2_logit")
  expect_equal(res_def$time, "bspline")
  expect_equal(res_def$offsets, "static")
  expect_equal(res_def$guesser, "taylor2")
  expect_equal(res_def$guesser_module, "taylor2")
  expect_equal(res_def$guess_type, 2L)
  expect_equal(res_def$solver, "halley2")
  expect_equal(res_def$solver_module, "halley2")
  expect_equal(res_def$solver_type, 2L)
  expect_equal(res_def$link, "logit")
  expect_false(res_def$is_dispatch)

  res_probit <- resolve_model_name(
    time = "bspline",
    offsets = "static",
    solver = "halley2",
    link = "probit",
    guesser = "auto"
  )
  expect_equal(res_probit$model_name, "bspline_static_pade_halley2_probit")
  expect_equal(res_probit$guesser, "pade")
  expect_equal(res_probit$guesser_module, "pade")
  expect_equal(res_probit$guess_type, 4L)
  expect_equal(res_probit$link, "probit")
  expect_false(res_probit$is_dispatch)
})

test_that("resolve_model_name resolves dynamic dispatch solvers", {
  res_dir <- resolve_model_name(
    time = "bspline",
    offsets = "static",
    solver = "direct",
    link = "logit",
    guesser = "auto"
  )
  expect_equal(res_dir$model_name, "bspline_static_dispatch_dispatch_logit")
  expect_equal(res_dir$solver, "direct")
  expect_equal(res_dir$solver_module, "dispatch")
  expect_equal(res_dir$guesser_module, "dispatch")
  expect_equal(res_dir$solver_type, 1L)
  expect_true(res_dir$is_dispatch)

  res_n2_probit <- resolve_model_name(
    time = "bspline",
    offsets = "static",
    solver = "newton2",
    link = "probit",
    guesser = "auto"
  )
  expect_equal(
    res_n2_probit$model_name,
    "bspline_static_dispatch_dispatch_probit"
  )
  expect_equal(res_n2_probit$solver, "newton2")
  expect_equal(res_n2_probit$solver_module, "dispatch")
  expect_equal(res_n2_probit$guesser_module, "dispatch")
  expect_equal(res_n2_probit$solver_type, 3L)
  expect_equal(res_n2_probit$link, "probit")
  expect_true(res_n2_probit$is_dispatch)
})

test_that("resolve_model_name resolves dynamic dispatch guessers", {
  res_zero <- resolve_model_name(
    time = "bspline",
    offsets = "static",
    solver = "halley2",
    link = "logit",
    guesser = "zero"
  )
  expect_equal(res_zero$model_name, "bspline_static_dispatch_dispatch_logit")
  expect_equal(res_zero$guesser, "zero")
  expect_equal(res_zero$guesser_module, "dispatch")
  expect_equal(res_zero$solver_module, "dispatch")
  expect_equal(res_zero$guess_type, 1L)
  expect_true(res_zero$is_dispatch)

  res_cond_probit <- resolve_model_name(
    time = "bspline",
    offsets = "static",
    solver = "halley2",
    link = "probit",
    guesser = "conditioned"
  )
  expect_equal(
    res_cond_probit$model_name,
    "bspline_static_dispatch_dispatch_probit"
  )
  expect_equal(res_cond_probit$guesser, "conditioned")
  expect_equal(res_cond_probit$guesser_module, "dispatch")
  expect_equal(res_cond_probit$solver_module, "dispatch")
  expect_equal(res_cond_probit$guess_type, 6L)
  expect_true(res_cond_probit$is_dispatch)
})

test_that("resolve_layer_model handles multilayer vs single-layer conversion", {
  # Concrete multi-layer with logit
  res_multi <- resolve_layer_model(
    imugap_options(link = "logit"),
    is_multilayer = TRUE
  )
  expect_equal(res_multi, "bspline_static_taylor2_halley2_logit")

  # Direct multi-layer (dispatched)
  res_multi_dir <- resolve_layer_model(
    imugap_options(link = "logit", solver = "direct"),
    is_multilayer = TRUE
  )
  expect_equal(res_multi_dir, "bspline_static_dispatch_dispatch_logit")

  # Single-layer conversion with logit
  res_single <- resolve_layer_model(
    imugap_options(link = "logit"),
    is_multilayer = FALSE
  )
  expect_equal(res_single, "bspline_single_logit")

  # Single-layer with probit
  res_single_probit <- resolve_layer_model(
    imugap_options(link = "probit"),
    is_multilayer = FALSE
  )
  expect_equal(res_single_probit, "bspline_single_probit")

  # Solver ignored in single-layer conversion (always <time>_single_<link>)
  res_h2_single <- resolve_layer_model(
    imugap_options(link = "logit", solver = "halley2"),
    is_multilayer = FALSE
  )
  expect_equal(res_h2_single, "bspline_single_logit")

  # Dedicated halley2 model retained in multi-layer
  res_h2_multi <- resolve_layer_model(
    imugap_options(link = "logit", solver = "halley2"),
    is_multilayer = TRUE
  )
  expect_equal(res_h2_multi, "bspline_static_taylor2_halley2_logit")

  # Dispatched solver retained in multi-layer
  res_n2_multi <- resolve_layer_model(
    imugap_options(link = "logit", solver = "newton2"),
    is_multilayer = TRUE
  )
  expect_equal(res_n2_multi, "bspline_static_dispatch_dispatch_logit")
})

test_that("imugap_options supports link = 'auto'", {
  opts_auto <- imugap_options(link = "auto")
  expect_s3_class(opts_auto, "imugap_options")
  expect_equal(opts_auto$link, "auto")
  expect_equal(opts_auto$model, "auto")
  expect_equal(opts_auto$guesser, "auto")
  expect_true(opts_auto$is_dispatch)

  # Update to logit resolves guesser to taylor2 and concrete compiled model
  opts_resolved_l <- update_imugap_options(opts_auto, "logit")
  expect_equal(opts_resolved_l$link, "logit")
  expect_equal(opts_resolved_l$link_requested, "auto")
  expect_equal(opts_resolved_l$guesser, "taylor2")
  expect_equal(opts_resolved_l$model, "bspline_static_taylor2_halley2_logit")

  # Update to probit resolves guesser to pade and concrete compiled model
  opts_resolved_p <- update_imugap_options(opts_auto, "probit")
  expect_equal(opts_resolved_p$link, "probit")
  expect_equal(opts_resolved_p$link_requested, "auto")
  expect_equal(opts_resolved_p$guesser, "pade")
  expect_equal(opts_resolved_p$model, "bspline_static_pade_halley2_probit")

  expect_error(
    update_imugap_options("not_options", "logit"),
    err_pattern(ERR_IMUGAP_OPTS_CLASS)
  )
})

test_that("resolve_link_auto selects link and computes expected metrics", {
  if (file.exists("data/observations_sim.rda")) {
    load("data/observations_sim.rda")
    load("data/locations_sim.rda")
    load("data/populations_sim.rda")
  } else if (file.exists("../../data/observations_sim.rda")) {
    load("../../data/observations_sim.rda")
    load("../../data/locations_sim.rda")
    load("../../data/populations_sim.rda")
  } else {
    data("observations_sim", package = "imuGAP")
    data("locations_sim", package = "imuGAP")
    data("populations_sim", package = "imuGAP")
  }

  obs_can <- canonicalize_observations(observations_sim)
  loc_can <- canonicalize_locations(locations_sim)
  pop_can <- canonicalize_populations(populations_sim, obs_can, loc_can)

  # On simulated data, small partition sizes (K < 20) and degenerate cells select logit
  res <- resolve_link_auto(obs_can, pop_can, loc_can)
  expect_type(res, "list")
  expect_equal(res$link, "logit")
  expect_true(nzchar(res$reason))
  expect_type(res$metrics, "list")
  expect_true(res$metrics$has_degenerate)
  expect_true(res$metrics$mean_k_per_parent < 20)
  expect_true(res$metrics$mean_sigma > 0)
  expect_true(res$metrics$max_sigma > 0)
  expect_true(res$metrics$max_cell_sigma >= res$metrics$max_sigma)

  # Construct synthetic probit-favoring scenario:
  # K = 25 children under root, mild dispersion, strictly interior rates, no 0/N counts
  n_children <- 25L
  loc_synth <- data.table::data.table(
    loc_id = c("Root", sprintf("Sub_%02d", seq_len(n_children))),
    parent_id = c(NA_character_, rep("Root", n_children)),
    population = c(n_children * 1000.0, rep(1000.0, n_children))
  )
  loc_synth_can <- canonicalize_locations(loc_synth)

  # Balanced observations across 3 cohorts
  obs_list <- list()
  pop_list <- list()
  obs_counter <- 1L
  for (c_idx in 1L:3L) {
    for (s_idx in seq_len(n_children)) {
      loc_name <- sprintf("Sub_%02d", s_idx)
      # Mild offsets around 0.50 coverage (between 45% and 55%)
      pos_count <- 45L + ((s_idx + c_idx) %% 11L)
      obs_list[[length(obs_list) + 1L]] <- data.table::data.table(
        obs_id = obs_counter,
        positive = pos_count,
        sample_n = 100L,
        censored = NA_real_
      )
      pop_list[[length(pop_list) + 1L]] <- data.table::data.table(
        obs_id = obs_counter,
        loc_id = loc_name,
        cohort = c_idx,
        age = 5L,
        dose = 1L,
        weight = 1.0
      )
      obs_counter <- obs_counter + 1L
    }
  }
  obs_synth <- data.table::rbindlist(obs_list)
  pop_synth <- data.table::rbindlist(pop_list)
  obs_synth_can <- canonicalize_observations(obs_synth)
  pop_synth_can <- canonicalize_populations(
    pop_synth,
    obs_synth_can,
    loc_synth_can
  )

  res_probit <- resolve_link_auto(obs_synth_can, pop_synth_can, loc_synth_can)
  expect_equal(res_probit$link, "probit")
  expect_false(res_probit$metrics$has_degenerate)
  expect_equal(res_probit$metrics$boundary_rate, 0.0)
  expect_true(res_probit$metrics$mean_k_per_parent >= 20.0)
  expect_true(res_probit$metrics$max_sigma <= 0.70)
  expect_true(res_probit$metrics$mean_sigma <= 0.70)
  expect_true(res_probit$metrics$max_cell_sigma <= 0.70)
  expect_match(res_probit$reason, "wide partitions")

  # Uninformative censored endpoints are dropped before resolve_link_auto(),
  # so they must not trigger has_degenerate or force logit.
  obs_with_uninf <- rbind(
    obs_synth,
    data.frame(
      obs_id = c("uninf_left", "uninf_right"),
      positive = c(100L, 0L),
      sample_n = c(100L, 100L),
      censored = c(0, 1)
    )
  )
  pop_with_uninf <- rbind(
    pop_synth,
    data.frame(
      obs_id = c("uninf_left", "uninf_right"),
      loc_id = c("C1", "C2"),
      cohort = c(1L, 1L),
      age = c(5L, 5L),
      dose = c(1L, 1L),
      weight = c(1.0, 1.0)
    )
  )
  obs_clean <- suppressWarnings(canonicalize_observations(obs_with_uninf))
  pop_clean <- suppressWarnings(
    canonicalize_populations(pop_with_uninf, obs_clean, loc_synth_can)
  )
  res_clean <- resolve_link_auto(obs_clean, pop_clean, loc_synth_can)
  expect_equal(res_clean$link, "probit")
  expect_false(res_clean$metrics$has_degenerate)
  expect_equal(res_clean$metrics$boundary_rate, 0.0)
})

test_that("resolve_link_auto weights mixed observations by population weight", {
  locs <- data.frame(
    loc_id = c("State", "C1", "C2"),
    parent_id = c(NA_character_, "State", "State")
  )
  # C1 (50/100) and C2 (80/100) plus a mixed observation (100/1000) split 0.9/0.1
  obs <- data.frame(
    obs_id = c("o1", "o2", "o_mix"),
    positive = c(50L, 80L, 100L),
    sample_n = c(100L, 100L, 1000L),
    censored = c(NA_real_, NA_real_, NA_real_)
  )
  pops <- data.frame(
    obs_id = c("o1", "o2", "o_mix", "o_mix"),
    loc_id = c("C1", "C2", "C1", "C2"),
    cohort = c(1L, 1L, 1L, 1L),
    age = c(5L, 5L, 5L, 5L),
    dose = c(1L, 1L, 1L, 1L),
    weight = c(1.0, 1.0, 0.9, 0.1)
  )
  loc_can <- canonicalize_locations(locs)
  obs_can <- canonicalize_observations(obs)
  pop_can <- canonicalize_populations(pops, obs_can, loc_can)

  res <- resolve_link_auto(obs_can, pop_can, loc_can)
  p1 <- (50 + 0.9 * 100 + 0.5) / (100 + 0.9 * 1000 + 1.0)
  p2 <- (80 + 0.1 * 100 + 0.5) / (100 + 0.1 * 1000 + 1.0)
  expected_sd <- stats::sd(stats::qlogis(c(p1, p2)))
  expect_equal(res$metrics$mean_sigma, expected_sd, tolerance = 1e-10)
})

test_that("resolve_link_auto derives partition size from full location tree", {
  n_children <- 25L
  locs <- data.frame(
    loc_id = c("State", paste0("C", seq_len(n_children))),
    parent_id = c(NA_character_, rep("State", n_children))
  )
  # Only 5 of 25 children are observed in cohort 1, with low spatial dispersion
  obs <- data.frame(
    obs_id = paste0("o", 1:5),
    positive = c(50L, 52L, 48L, 51L, 49L),
    sample_n = rep(100L, 5),
    censored = rep(NA_real_, 5)
  )
  pops <- data.frame(
    obs_id = paste0("o", 1:5),
    loc_id = paste0("C", 1:5),
    cohort = rep(1L, 5),
    age = rep(5L, 5),
    dose = rep(1L, 5),
    weight = rep(1.0, 5)
  )
  loc_can <- canonicalize_locations(locs)
  obs_can <- canonicalize_observations(obs)
  pop_can <- canonicalize_populations(pops, obs_can, loc_can)

  res <- resolve_link_auto(obs_can, pop_can, loc_can)
  expect_equal(res$metrics$mean_k_per_parent, n_children)
  expect_equal(res$link, "probit")
})

# --- helpers -----------------------------------------------------------------

make_3layer_locs <- function() {
  data.frame(
    loc_id = c("state", "cnty1", "cnty2", "schlA", "schlB"),
    parent_id = c(NA, "state", "state", "cnty1", "cnty1")
  )
}

make_2layer_locs <- function() {
  data.frame(
    loc_id = c("state", "cnty1", "cnty2"),
    parent_id = c(NA, "state", "state")
  )
}

make_minimal_obs <- function() {
  data.frame(
    obs_id = c("o1", "o2"),
    positive = c(5L, 10L),
    sample_n = c(10L, 20L)
  )
}

make_minimal_pops <- function() {
  data.frame(
    obs_id = c("o1", "o2"),
    loc_id = c("schlA", "schlB"),
    cohort = c(1L, 1L),
    age = c(5L, 5L),
    dose = c(1L, 2L),
    weight = c(1.0, 1.0)
  )
}

# --- error paths -------------------------------------------------------------

test_that("sampling propagates validation errors from canonicalize_observations", {
  bad_obs <- data.frame(
    obs_id = c("o1", "o2"),
    positive = c(5L, 10L)
  )
  expect_error(
    imuGAP::sampling(
      observations = bad_obs,
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    ),
    "sample_n"
  )
})

test_that("sampling propagates validation errors from canonicalize_populations", {
  bad_pops <- make_minimal_pops()
  bad_pops$dose <- c(1L, 99L)
  expect_error(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = bad_pops,
      locations = make_3layer_locs()
    ),
    "dose"
  )

  # Incompatible dose schedule via imugap_opts (schedule requires 3 doses, but pops only has 2)
  expect_error(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imugap_options(dose_schedule = c(1, 4, 7))
    ),
    err_pattern(ERR_DOSE_FINAL_NOT_OBSERVED, n_doses = 3L)
  )
})

# --- data assembly path ------------------------------------------------------
#
# Mock rstan::sampling with with_mocked_bindings so imuGAP::sampling() runs the
# assembly pipeline but the mock captures stan_opts in lieu of sampling.

with_captured_sampling <- function(code) {
  captured_env <- new.env()
  captured_env$captured <- NULL
  fake <- function(...) {
    captured_env$captured <- list(...)
    structure(list(), class = "stanfit_mock")
  }
  testthat::with_mocked_bindings(
    {
      result <- force(code)
      list(result = result, captured = captured_env$captured)
    },
    sampling = fake,
    .package = "rstan"
  )
}

test_that("sampling() raises imugap_no_draws when the sampler produces no draws", {
  # rstan returns an empty mode-2 stanfit on failed init; imuGAP must not pass it
  # through silently (#107). new("stanfit") is a real S4 stanfit with an empty
  # @sim, matching what a failed initialization produces.
  empty_fit <- methods::new("stanfit")
  expect_error(
    with_mocked_bindings(
      suppressWarnings(imuGAP::sampling(
        observations = make_minimal_obs(),
        populations = make_minimal_pops(),
        locations = make_3layer_locs()
      )),
      sampling = function(...) empty_fit,
      .package = "rstan"
    ),
    class = "imugap_no_draws"
  )
})

test_that("sampling assembles stan_opts$data with all expected fields", {
  out <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    )
  ))
  expect_s3_class(out$result, "imugap_fit")
  expect_s3_class(out$result$raw_fit, "stanfit_mock")
  d <- out$captured$data
  expect_true(is.list(d))
  expected_fields <- c(
    "n_yr",
    "n_cohort",
    "n_locs",
    "n_layers",
    "layer_starts",
    "n_parent_locs",
    "parent_loc_id",
    "parent_child_starts",
    "n_doses",
    "n_intervals",
    "dt_vec",
    "dose_sched",
    "age_to_interval_map",
    "k_bs",
    "bs",
    "n_obs_unmixed_uncensored",
    "y_obs_unmixed_uncensored",
    "y_smp_unmixed_uncensored",
    "w_cohort_unmixed_uncensored",
    "w_age_unmixed_uncensored",
    "w_dose_unmixed_uncensored",
    "w_loc_unmixed_uncensored",
    "n_obs_mixed_uncensored",
    "y_obs_mixed_uncensored",
    "y_smp_mixed_uncensored",
    "n_weights_mixed_uncensored",
    "obs_bounds_mixed_uncensored",
    "w_cohort_mixed_uncensored",
    "w_age_mixed_uncensored",
    "w_dose_mixed_uncensored",
    "w_loc_mixed_uncensored",
    "weights_mixed_uncensored",
    "n_obs_unmixed_right",
    "y_obs_unmixed_right",
    "y_smp_unmixed_right",
    "w_cohort_unmixed_right",
    "w_age_unmixed_right",
    "w_dose_unmixed_right",
    "w_loc_unmixed_right",
    "n_obs_mixed_right",
    "y_obs_mixed_right",
    "y_smp_mixed_right",
    "n_weights_mixed_right",
    "obs_bounds_mixed_right",
    "w_cohort_mixed_right",
    "w_age_mixed_right",
    "w_dose_mixed_right",
    "w_loc_mixed_right",
    "weights_mixed_right",
    "n_obs_unmixed_left",
    "y_obs_unmixed_left",
    "y_smp_unmixed_left",
    "w_cohort_unmixed_left",
    "w_age_unmixed_left",
    "w_dose_unmixed_left",
    "w_loc_unmixed_left",
    "n_obs_mixed_left",
    "y_obs_mixed_left",
    "y_smp_mixed_left",
    "n_weights_mixed_left",
    "obs_bounds_mixed_left",
    "w_cohort_mixed_left",
    "w_age_mixed_left",
    "w_dose_mixed_left",
    "w_loc_mixed_left",
    "weights_mixed_left",
    "predict_mode",
    "compute_log_lik",
    "num_threads"
  )
  expect_true(all(expected_fields %in% names(d)))
})

test_that("sampling data assembly produces sane derived values", {
  obs <- make_minimal_obs()
  pops <- make_minimal_pops()
  locs <- make_3layer_locs()
  opts <- imuGAP::imugap_options()
  st_opts <- flexstanr::stan_options(threading = TRUE)
  default_threads <- if (is.null(st_opts$threads_per_chain)) {
    1L
  } else {
    st_opts$threads_per_chain
  }
  out <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(observations = obs, populations = pops, locations = locs)
  ))
  d <- out$captured$data
  expect_equal(d$n_obs_unmixed_uncensored + d$n_obs_mixed_uncensored, nrow(obs))
  expect_equal(d$n_obs_unmixed_right + d$n_obs_mixed_right, 0L)
  expect_equal(d$n_obs_unmixed_left + d$n_obs_mixed_left, 0L)
  expect_equal(d$n_doses, length(opts$dose_schedule))
  expect_equal(d$predict_mode, 0)
  expect_equal(d$num_threads, default_threads)
  expect_gte(d$num_threads, 1L)
  expect_equal(d$n_locs, 5L)
  expect_equal(d$n_layers, 3L)
  expect_equal(as.integer(d$layer_starts), c(1L, 2L, 4L))
  expect_equal(as.integer(d$parent_child_starts), c(2L, 4L))
  expect_equal(nrow(d$dose_sched), d$n_intervals)
  expect_equal(ncol(d$dose_sched), d$n_doses)
})

test_that("sampling respects explicit single-threaded and multi-threaded options", {
  obs <- make_minimal_obs()
  pops <- make_minimal_pops()
  locs <- make_3layer_locs()

  out_single <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = obs,
      populations = pops,
      locations = locs,
      stan_opts = flexstanr::stan_options(threading = FALSE)
    )
  ))
  expect_equal(out_single$captured$data$num_threads, 1L)
})

test_that("sampling forwards observation positive/sample_n into stan data", {
  obs <- make_minimal_obs()
  out <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = obs,
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    )
  ))
  d <- out$captured$data
  expect_setequal(
    c(d$y_obs_unmixed_uncensored, d$y_obs_mixed_uncensored),
    obs$positive
  )
  expect_setequal(
    c(d$y_smp_unmixed_uncensored, d$y_smp_mixed_uncensored),
    obs$sample_n
  )
})

test_that("sampling translates model from imugap_opts and hierarchy depth to stan model", {
  # Multi-layer hierarchy dispatches to specialized halley2 multi-layer Stan model
  out_multi <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    )
  ))
  expect_s4_class(out_multi$captured$object, "stanmodel")
  expect_equal(
    out_multi$captured$object@model_name,
    "bspline_static_taylor2_halley2_logit"
  )
  expect_null(out_multi$captured$data$guess_type)
  expect_null(out_multi$captured$data$solver_type)

  # Explicit direct solver multi-layer hierarchy dispatches to dispatch model
  out_multi_direct <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(solver = "direct")
    )
  ))
  expect_s4_class(out_multi_direct$captured$object, "stanmodel")
  expect_equal(
    out_multi_direct$captured$object@model_name,
    "bspline_static_dispatch_dispatch_logit"
  )
  expect_equal(out_multi_direct$captured$data$guess_type, 2L)
  expect_equal(out_multi_direct$captured$data$solver_type, 1L)

  # Multi-layer with custom guesser dispatches to bspline_static_dispatch_dispatch_logit
  out_multi_guesser <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(guesser = "zero")
    )
  ))
  expect_s4_class(out_multi_guesser$captured$object, "stanmodel")
  expect_equal(
    out_multi_guesser$captured$object@model_name,
    "bspline_static_dispatch_dispatch_logit"
  )
  expect_equal(out_multi_guesser$captured$data$guess_type, 1L)
  expect_equal(out_multi_guesser$captured$data$solver_type, 2L)

  # 1-layer hierarchy dispatches to specialized single-layer Stan model
  locs1 <- data.frame(loc_id = "state", parent_id = NA)
  pops1 <- data.frame(
    obs_id = c("o1", "o2"),
    loc_id = c("state", "state"),
    cohort = c(1L, 1L),
    age = c(5L, 5L),
    dose = c(1L, 2L),
    weight = c(1.0, 1.0)
  )
  out_single <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = pops1,
      locations = locs1
    )
  ))
  expect_s4_class(out_single$captured$object, "stanmodel")
  expect_equal(
    out_single$captured$object@model_name,
    "bspline_single_logit"
  )

  # Probit multi-layer hierarchy dispatches to bspline_static_pade_halley2_probit
  out_multi_probit <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(link = "probit")
    )
  ))
  expect_s4_class(out_multi_probit$captured$object, "stanmodel")
  expect_equal(
    out_multi_probit$captured$object@model_name,
    "bspline_static_pade_halley2_probit"
  )
  expect_null(out_multi_probit$captured$data$guess_type)
  expect_null(out_multi_probit$captured$data$solver_type)

  # Multi-layer with selectable solver dispatches to bspline_static_dispatch_dispatch_logit
  out_multi_dispatch <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(solver = "newton2")
    )
  ))
  expect_s4_class(out_multi_dispatch$captured$object, "stanmodel")
  expect_equal(
    out_multi_dispatch$captured$object@model_name,
    "bspline_static_dispatch_dispatch_logit"
  )
  expect_equal(out_multi_dispatch$captured$data$guess_type, 2L)
  expect_equal(out_multi_dispatch$captured$data$solver_type, 3L)

  # Probit multi-layer with selectable solver dispatches to bspline_static_dispatch_dispatch_probit
  out_multi_dispatch_probit <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(link = "probit", solver = "newton2")
    )
  ))
  expect_s4_class(out_multi_dispatch_probit$captured$object, "stanmodel")
  expect_equal(
    out_multi_dispatch_probit$captured$object@model_name,
    "bspline_static_dispatch_dispatch_probit"
  )
  expect_equal(out_multi_dispatch_probit$captured$data$guess_type, 4L)
  expect_equal(out_multi_dispatch_probit$captured$data$solver_type, 3L)

  # Probit single-layer hierarchy dispatches to bspline_single_probit
  out_single_probit <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = pops1,
      locations = locs1,
      imugap_opts = imuGAP::imugap_options(link = "probit")
    )
  ))
  expect_s4_class(out_single_probit$captured$object, "stanmodel")
  expect_equal(
    out_single_probit$captured$object@model_name,
    "bspline_single_probit"
  )
})

test_that("sampling forwards extra stan_opts (e.g. iter, chains)", {
  out <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      stan_opts = flexstanr::stan_options(iter = 100, chains = 1, refresh = 0)
    )
  ))
  expect_equal(out$captured$iter, 100)
  expect_equal(out$captured$chains, 1)
  expect_equal(out$captured$refresh, 0)
})

test_that("sampling passes solver_type and guess_type to Stan data", {
  out_default <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    )
  ))
  expect_null(out_default$captured$data$solver_type)
  expect_null(out_default$captured$data$guess_type)

  out_direct <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(solver = "direct")
    )
  ))
  expect_equal(out_direct$captured$data$solver_type, 1L)
  expect_equal(out_direct$captured$data$guess_type, 2L)

  out_guesser <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(guesser = "taylor4")
    )
  ))
  expect_equal(out_guesser$captured$data$solver_type, 2L)
  expect_equal(out_guesser$captured$data$guess_type, 3L)

  out_halley2 <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = imuGAP::imugap_options(solver = "halley2")
    )
  ))
  expect_null(out_halley2$captured$data$solver_type)
  expect_null(out_halley2$captured$data$guess_type)
})

test_that("sampling returns a structured imugap_fit object", {
  out <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    )
  ))
  fit <- out$result
  expect_s3_class(fit, "imugap_fit")
  expect_named(
    fit,
    c("raw_fit", "settings", "data", "locations", "diagnostics"),
    ignore.order = TRUE
  )
  expect_s3_class(fit$locations, "data.table")
  expect_named(
    fit$settings,
    c("model_name", "imugap_opts", "stan_opts"),
    ignore.order = TRUE
  )
  expect_equal(fit$settings$model_name, "bspline_static_taylor2_halley2_logit")
  expect_named(
    fit$settings$imugap_opts,
    c(
      "compute_log_lik",
      "df",
      "dose_schedule",
      "time",
      "offsets",
      "link",
      "link_requested",
      "auto_link_diagnostics",
      "solver",
      "solver_module",
      "solver_type",
      "guesser",
      "guesser_module",
      "guess_type",
      "is_dispatch",
      "model"
    ),
    ignore.order = TRUE
  )
})

test_that("sampling errors when stan_opts was not built by stan_options()", {
  # A hand-built list carries no backend tag; sampling() must reject it before
  # reaching the sampler (so this needs no Stan compilation).
  expect_error(
    suppressWarnings(imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      stan_opts = list(chains = 1)
    )),
    "stan_options"
  )
})

test_that("sampling errors when imugap_opts is not an imugap_options object", {
  expect_error(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      imugap_opts = list(model = "unsupported_model")
    ),
    err_pattern(ERR_IMUGAP_OPTS_CLASS)
  )
})

test_that("sampling drops z_layer and raw_phi_mat by default in multi-layer models", {
  out_multi <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs()
    )
  ))
  expect_equal(out_multi$captured$pars, c("z_layer", "raw_phi_mat"))
  expect_false(out_multi$captured$include)

  # Custom pars in stan_opts overrides default parameter dropping
  out_custom <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = make_minimal_pops(),
      locations = make_3layer_locs(),
      stan_opts = flexstanr::stan_options(pars = c("beta_bs", "off_layer"))
    )
  ))
  expect_equal(out_custom$captured$pars, c("beta_bs", "off_layer"))
  expect_true(
    is.null(out_custom$captured$include) || isTRUE(out_custom$captured$include)
  )

  # Single-layer models do not drop z_layer
  locs1 <- data.frame(loc_id = "state", parent_id = NA)
  pops1 <- data.frame(
    obs_id = c("o1", "o2"),
    loc_id = c("state", "state"),
    cohort = c(1L, 1L),
    age = c(5L, 5L),
    dose = c(1L, 2L),
    weight = c(1.0, 1.0)
  )
  out_single <- with_captured_sampling(suppressWarnings(
    imuGAP::sampling(
      observations = make_minimal_obs(),
      populations = pops1,
      locations = locs1
    )
  ))
  expect_null(out_single$captured$pars)
})

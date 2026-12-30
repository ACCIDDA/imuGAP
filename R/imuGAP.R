#' @title Build sparse interval evaluation schedule
#'
#' @param dose_schedule integer vector of dose eligibility changepoints.
#' @param ages integer vector of observed ages.
#'
#' @return a named list, containing `n_intervals`, `dt_vec`, `dose_sched`, and
#'   `age_to_interval_map`.
#'
#' @keywords internal
#' @noRd
build_interval_schedule <- function(dose_schedule, ages) {
  stop_fmt_if(
    is.null(ages) || length(ages) == 0L || all(is.na(ages)),
    ERR_AGES_EMPTY
  )
  max_age <- max(ages, na.rm = TRUE)
  stop_fmt_if(length(dose_schedule) == 0L, ERR_DOSE_SCHEDULE_EMPTY)
  valid_sched <- dose_schedule[dose_schedule >= 1L & dose_schedule <= max_age]
  stop_fmt_if(
    length(valid_sched) == 0L,
    ERR_DOSE_SCHED_OOB,
    max_age = max_age
  )
  valid_ages <- ages[ages >= 1L & ages <= max_age]
  stop_fmt_if(
    length(valid_ages) == 0L,
    ERR_AGES_OOB,
    max_age = max_age
  )
  eval_ages <- sort(unique(c(valid_sched, valid_ages, max_age)))
  t_points <- c(0L, eval_ages)
  dt_vec <- as.numeric(diff(t_points))
  n_intervals <- length(eval_ages)

  dose_sched_mat <- matrix(
    0.0,
    nrow = n_intervals,
    ncol = length(dose_schedule)
  )
  for (k in seq_along(dose_schedule)) {
    dose_sched_mat[, k] <- as.numeric(eval_ages > dose_schedule[k])
  }

  matched <- match(seq_len(max_age), eval_ages)
  if (anyNA(matched)) {
    idx <- findInterval(seq_len(max_age), t_points, left.open = TRUE)
    idx[idx < 1L] <- 1L
    idx[idx > n_intervals] <- n_intervals
    matched[is.na(matched)] <- idx[is.na(matched)]
  }

  list(
    n_intervals = n_intervals,
    dt_vec = dt_vec,
    dose_sched = dose_sched_mat,
    age_to_interval_map = matched
  )
}

#' @title Slice weights data.table for Stan input
#'
#' @param wts_dt canonicalized `[data.table()]` of weights mapping, corresponding
#'   to the canonicalized `populations` input from `[canonicalize_populations()]`.
#' @param obs_dt canonicalized `[data.table()]` of observations slice from
#'   `[canonicalize_observations()]`.
#' @param suffix character suffix appended to output list element names.
#'
#' @return a named list, formatted for Stan data consumption.
#'
#' @keywords internal
#' @noRd
#' @autoglobal
slice_weights <- function(wts_dt, obs_dt, suffix) {
  res <- if (nrow(obs_dt) == 0L) {
    list(
      n_obs_unmixed = 0L,
      y_obs_unmixed = integer(0),
      y_smp_unmixed = integer(0),
      w_cohort_unmixed = integer(0),
      w_age_unmixed = integer(0),
      w_dose_unmixed = integer(0),
      w_loc_unmixed = integer(0),
      n_obs_mixed = 0L,
      y_obs_mixed = integer(0),
      y_smp_mixed = integer(0),
      n_weights_mixed = 0L,
      obs_bounds_mixed = integer(0),
      w_cohort_mixed = integer(0),
      w_age_mixed = integer(0),
      w_dose_mixed = integer(0),
      w_loc_mixed = integer(0),
      weights_mixed = numeric(0)
    )
  } else {
    w <- wts_dt[obs_dt, on = .(obs_c_id), nomatch = NULL]
    w_counts <- w[, .(n_w = .N), by = obs_c_id]
    unmixed_c_ids <- w_counts[n_w == 1L, obs_c_id]
    mixed_c_ids <- w_counts[n_w > 1L, obs_c_id]

    obs_unmixed_idx <- which(obs_dt$obs_c_id %in% unmixed_c_ids)
    obs_mixed_idx <- which(obs_dt$obs_c_id %in% mixed_c_ids)

    w_unmixed <- w[obs_c_id %in% unmixed_c_ids]
    if (nrow(w_unmixed) > 0L) {
      unmixed_order <- match(
        obs_dt$obs_c_id[obs_unmixed_idx],
        w_unmixed$obs_c_id
      )
      w_unmixed <- w_unmixed[unmixed_order]
    }

    w_mixed <- w[obs_c_id %in% mixed_c_ids]
    if (nrow(w_mixed) > 0L) {
      mixed_order <- match(w_mixed$obs_c_id, obs_dt$obs_c_id[obs_mixed_idx])
      w_mixed <- w_mixed[order(mixed_order)]
      w_mixed[, range_start := seq_len(.N)]
      w_mixed[, range_start := min(range_start), by = obs_c_id]
      obs_bounds_mixed <- unique(w_mixed$range_start)
    } else {
      obs_bounds_mixed <- integer(0)
    }

    list(
      n_obs_unmixed = length(obs_unmixed_idx),
      y_obs_unmixed = obs_dt$positive[obs_unmixed_idx],
      y_smp_unmixed = obs_dt$sample_n[obs_unmixed_idx],
      w_cohort_unmixed = w_unmixed$cohort,
      w_age_unmixed = w_unmixed$age,
      w_dose_unmixed = w_unmixed$dose,
      w_loc_unmixed = w_unmixed$loc_c_id,
      n_obs_mixed = length(obs_mixed_idx),
      y_obs_mixed = obs_dt$positive[obs_mixed_idx],
      y_smp_mixed = obs_dt$sample_n[obs_mixed_idx],
      n_weights_mixed = nrow(w_mixed),
      obs_bounds_mixed = obs_bounds_mixed,
      w_cohort_mixed = w_mixed$cohort,
      w_age_mixed = w_mixed$age,
      w_dose_mixed = w_mixed$dose,
      w_loc_mixed = w_mixed$loc_c_id,
      weights_mixed = w_mixed$weight
    )
  }
  stats::setNames(res, paste0(names(res), "_", suffix))
}

#' @title Pass observation stream vectors to Stan as arrays
#'
#' @description
#' Stan declares the non-count elements of an observation stream as arrays or vectors,
#' but the backends pass a length-one R vector as a scalar. Converting them with
#' `as.array()` keeps a stream with a single observation, or a single weight, valid.
#'
#' @param stream a named list from `slice_weights()`.
#'
#' @return the list, with every element not named like a count (`n_*`) an array.
#'
#' @keywords internal
#' @noRd
as_stan_arrays <- function(stream) {
  is_count <- startsWith(names(stream), "n_")
  stream[!is_count] <- lapply(stream[!is_count], as.array)
  stream
}

#' @title Generate initial values for Stan sampling
#'
#' @description
#' Generates a named list of initial parameter values for Stan chains based on
#' empirical survey observations, dose schedule, and location hierarchy.
#'
#' @param dat_stan named list of data formatted for Stan input.
#' @param model character string specifying the link model (`"logit"` or `"probit"`).
#'
#' @return a named list, of initial parameter arrays for Stan.
#'
#' @keywords internal
#' @noRd
generate_inits <- function(dat_stan, model) {
  y_all <- c(
    dat_stan$y_obs_unmixed_uncensored,
    dat_stan$y_obs_mixed_uncensored,
    dat_stan$y_obs_unmixed_right,
    dat_stan$y_obs_mixed_right
  )
  smp_all <- c(
    dat_stan$y_smp_unmixed_uncensored,
    dat_stan$y_smp_mixed_uncensored,
    dat_stan$y_smp_unmixed_right,
    dat_stan$y_smp_mixed_right
  )

  mean_cov <- if (length(y_all) > 0L && sum(smp_all) > 0) {
    sum(y_all) / sum(smp_all)
  } else {
    0.85
  }
  if (is.na(mean_cov) || is.nan(mean_cov)) {
    mean_cov <- 0.85
  }
  baseline_phi <- pmax(0.01, pmin(0.5, 1 - mean_cov))

  inits <- list(
    lambda_raw = array(
      log(rep(3, dat_stan$n_doses)) + stats::rnorm(dat_stan$n_doses, 0, 0.05),
      dim = dat_stan$n_doses
    )
  )

  # Multilayer spatial hierarchy parameters (if present in dat_stan)
  if (isTRUE(dat_stan$n_layers >= 2L)) {
    n_unconstrained <- (dat_stan$n_locs - 1L) - dat_stan$n_parent_locs
    inits$sigma_layer <- array(
      abs(stats::rnorm(dat_stan$n_layers - 1L, 0.5, 0.1)),
      dim = dat_stan$n_layers - 1L
    )
    inits$z_layer <- array(
      stats::rnorm(n_unconstrained, 0, 0.05),
      dim = n_unconstrained
    )
  }

  init_beta <- rep(
    if (identical(model, "logit")) {
      stats::qlogis(baseline_phi)
    } else {
      stats::qnorm(baseline_phi)
    },
    dat_stan$k_bs
  ) +
    stats::rnorm(dat_stan$k_bs, 0, 0.05)
  inits$beta_bs <- array(init_beta, dim = dat_stan$k_bs)

  inits
}

#' @title Make Stan initialization function
#'
#' @description
#' Returns a 0-argument function suitable for passing to `fit_model(init = ...)`.
#'
#' @param dat_stan named list of data formatted for Stan input.
#' @param model character string specifying the link model (`"logit"` or `"probit"`).
#'
#' @return a function, 0-argument function returning a list of initial parameter values.
#'
#' @keywords internal
#' @noRd
make_init_fn <- function(dat_stan, model) {
  function() {
    generate_inits(dat_stan, model = model)
  }
}

#' @title Immunity: Geographic & Age-based Projection, `imuGAP`
#'
#' @description
#' Fits the imuGAP Bayesian hierarchical vaccine coverage estimation model across
#' arbitrary user-specified location partitions, birth cohorts, ages, and vaccine
#' doses.
#'
#' @inheritParams canonicalize_observations
#' @inheritParams canonicalize_populations
#' @inheritParams canonicalize_locations
#' @param imugap_opts options for the `imuGAP` model, created by `[imugap_options()]`.
#' @param stan_opts sampler configuration created by `[stan_options()]`
#'   (see `[flexstanr::stan_options()]` for details on supported sampler arguments,
#'   including `iter`, `chains`, `cores`, `seed`, and `backend`).
#'   The `{imuGAP}` models support multicore calculation, so the default invocation
#'   uses `threading = TRUE`.
#'
#' @return an object of class `imugap_fit`, wrapping the raw `stanfit` (or
#'   `CmdStanMCMC`) object along with model settings and dataset metadata. For multi-layer
#'   models, retained draws include orthonormalized offsets `off_layer` and hierarchical
#'   shifts `mu_offset` (with unconstrained `z_layer` and intermediate `raw_phi_mat` omitted
#'   by default unless overridden via custom `stan_opts`). `diagnostics` holds the
#'   convergence checks (see [check_fit()]).
#'
#' @details
#' `sampling()` automatically inspects the depth of the location hierarchy
#' supplied in `locations` via `[canonicalize_locations()]` and `[assemble_layer_data()]`:
#' - **Single-layer (1 layer)**: When only a root location is supplied,
#'   `sampling()` automatically dispatches to the optimized single-location model.
#' - **Multi-layer (>= 2 layers)**: When hierarchical sub-locations are
#'   supplied (e.g., 2-layer state -> county, 3-layer state -> county -> school,
#'   or deeper trees), `sampling()` dispatches to the general hierarchical model
#'   with partial pooling across layer-specific variance components.
#'
#' In multi-layer models, unconstrained population offsets (`z_layer`) and intermediate
#' link matrices (`raw_phi_mat`) are omitted from retained draws by default to save memory,
#' while the full orthonormalized offsets (`off_layer`) and hierarchical shifts (`mu_offset`)
#' are retained. To compute coverage probabilities or link-scale parameters for any or all
#' locations and cohorts from retained draws, use `[compute_phi()]`. If you require `z_layer`
#' or `raw_phi_mat` draws directly or wish to retain a specific set of parameters, specify
#' `pars` explicitly in `stan_opts = stan_options(pars = ...)`.
#'
#' If the Stan sampler fails to initialize and produces no draws (for the rstan
#' backend, a mode-2 `stanfit` with an empty `@sim`), `sampling()` raises an
#' error of class `imugap_no_draws` rather than returning an empty fit, so the
#' failure can be handled with `tryCatch()`. The check is backend-agnostic (see
#' `backend_has_draws()`).
#'
#' After sampling, `sampling()` runs the checks in [check_fit()] and signals
#' an `imugap_convergence_warning` when the fit fails one. If the checks cannot
#' be computed, `diagnostics` is `NULL` and an `imugap_diagnostics_failed`
#' warning is signaled instead.
#'
#' @examplesIf interactive()
#' \donttest{
#' data("locations_sim")
#' data("observations_sim")
#' data("populations_sim")
#' st_opts <- stan_options(chains = 2, iter = 500)
#' sampling(
#'   observations_sim, populations_sim, locations_sim,
#'   stan_opts = st_opts
#' )
#' }
#'
#' @autoglobal
#' @export
sampling <- function(
  observations,
  populations,
  locations,
  imugap_opts = imugap_options(),
  stan_opts = stan_options(threading = TRUE)
) {
  stop_fmt_if(!inherits(imugap_opts, "imugap_options"), ERR_IMUGAP_OPTS_CLASS)
  stan_opts <- canonicalize_stan_options(stan_opts)

  # check location argument and determine hierarchy depth
  loc_info <- canonicalize_locations(locations)
  n_layers <- max(loc_info$layer)
  is_multilayer <- n_layers > 1L

  # check observations argument
  obs <- canonicalize_observations(observations)

  # check populations - confirm wts locations
  wts <- canonicalize_populations(
    populations,
    obs,
    loc_info,
    imugap_opts = imugap_opts
  )

  # dynamically resolve link function if requested as "auto"
  if (identical(imugap_opts$link, "auto")) {
    auto_res <- resolve_link_auto(obs, wts, loc_info)
    imugap_opts <- update_imugap_options(
      imugap_opts,
      link = auto_res$link,
      diagnostics = auto_res
    )
  }

  # resolve concrete Stan model name based on hierarchy depth
  model_name <- resolve_layer_model(
    imugap_opts = imugap_opts,
    is_multilayer = is_multilayer
  )
  link <- imugap_opts$link

  dose_sched_opts <- imugap_opts$dose_schedule
  df_opts <- imugap_opts$df

  layer_data <- if (is_multilayer) {
    assemble_layer_data(loc_info)
  } else {
    NULL
  }

  bsp <- splines::bs(
    seq_len(wts[, diff(range(cohort)) + 1L]),
    df = df_opts,
    intercept = TRUE
  )

  sched_info <- build_interval_schedule(
    dose_sched_opts,
    wts$age
  )

  st_uncensored <- slice_weights(wts, obs[is.na(censored)], "uncensored")
  st_right <- slice_weights(wts, obs[censored == 1], "right")
  st_left <- slice_weights(wts, obs[censored == 0], "left")

  # prepare dat_stan
  dat_stan <- c(
    list(
      n_yr = max(wts$age),
      n_cohort = max(wts$cohort)
    ),
    if (is_multilayer) layer_data,
    if (is_multilayer && isTRUE(imugap_opts$is_dispatch)) {
      list(
        guess_type = imugap_opts$guess_type,
        solver_type = imugap_opts$solver_type
      )
    },
    list(
      n_doses = length(dose_sched_opts),
      n_intervals = sched_info$n_intervals,
      dt_vec = sched_info$dt_vec,
      dose_sched = sched_info$dose_sched,
      age_to_interval_map = sched_info$age_to_interval_map,
      k_bs = ncol(bsp),
      bs = bsp
    ),
    st_uncensored,
    st_right,
    st_left,
    list(
      predict_mode = 0L,
      compute_log_lik = as.integer(isTRUE(imugap_opts$compute_log_lik)),
      num_threads = stan_opts$threads_per_chain
    )
  )

  # Drop unconstrained latent spatial innovation parameters (z_layer) and
  # intermediate unrolled link matrices (raw_phi_mat) by default in multi-layer
  # models, while returning the full orthonormalized offsets (off_layer) and
  # parent aggregation shifts (mu_offset).
  # If the user explicitly requested custom `pars` in stan_opts, respect user selection.
  drop_pars <- if (is.null(stan_opts$pars) && is_multilayer) {
    c("z_layer", "raw_phi_mat")
  } else {
    NULL
  }

  raw_fit <- flexstanr::fit_model(
    model_name,
    dat_stan,
    init = make_init_fn(dat_stan, model = link),
    stan_opts,
    drop_pars = drop_pars,
    package = "imuGAP"
  )

  # fit_model() dispatches to the active backend, so the fit may be an rstan
  # stanfit or a cmdstanr CmdStanMCMC. A sampler that fails to initialize can
  # return an empty fit rather than erroring (rstan does this with a mode-2
  # stanfit); passing it through would let a caller using tryCatch(error=)
  # mistake the failure for success. Detect the no-draws case in a
  # backend-agnostic way and raise a typed error instead. (#107)
  if (!flexstanr::backend_has_draws(raw_fit)) {
    stop(errorCondition(
      paste0(
        "the Stan sampler produced no draws; it most likely failed to ",
        "initialize on a data or dimension problem, so no usable fit was ",
        "produced."
      ),
      class = "imugap_no_draws"
    ))
  }

  # A fit that ran can still be untrustworthy. Compute the standard checks so
  # callers can read a verdict instead of parsing Stan's console text (#158).
  # A failure here must not discard a completed fit, so it becomes a warning.
  diagnostics <- tryCatch(diagnose_fit(raw_fit), error = function(e) {
    reason <- conditionMessage(e)
    message <- format_message(MSG_FIT_DIAGNOSTICS_FAILED, reason = reason)
    id <- "MSG_FIT_DIAGNOSTICS_FAILED"
    warn_fit("imugap_diagnostics_failed", id, message, list(parent = e))
    NULL
  })

  fit <- structure(
    list(
      raw_fit = raw_fit,
      settings = list(
        model_name = model_name,
        imugap_opts = imugap_opts,
        stan_opts = stan_opts
      ),
      data = dat_stan,
      locations = loc_info,
      diagnostics = diagnostics
    ),
    class = "imugap_fit"
  )
  if (!is.null(diagnostics)) {
    warn_if_unreliable(diagnostics)
  }
  fit
}

#' @title Custom imuGAP fit extraction
#'
#' @description
#' Thin wrapper around backend extract to extract typical imuGAP parameters.
#' @param fit an object of class `imugap_fit` returned by `[sampling()]`.
#' @param pars character vector of parameter names to extract (default: `"beta_bs"`).
#' @param ... additional arguments passed to the backend extract method.
#'
#' @return a list, of extracted parameter arrays as returned by the backend.
#'
#' @examples
#' data("fit_sim")
#' extract_imugap(fit_sim)
#' extract_imugap(fit_sim, pars = "lambda_raw")
#'
#' @export
extract_imugap <- function(fit, pars = c("beta_bs"), ...) {
  stop_fmt_if(!inherits(fit, "imugap_fit"), ERR_NOT_IMUGAP_FIT, name = "fit")
  backend_extract(fit$raw_fit, pars = pars, ...)
}

#' @title Build an empty observation stream structure
#'
#' @description
#' Constructs an empty observation stream list with zero counts and empty vectors
#' matching the Stan data layout for unmixed and mixed observation components.
#'
#' @param suffix character suffix for variable names (e.g. `"right"`, `"left"`).
#'
#' @return a named [list()] containing empty observation stream elements.
#'
#' @keywords internal
#' @noRd
make_empty_stream <- function(suffix) {
  stats::setNames(
    list(
      0L,
      integer(0),
      integer(0),
      integer(0),
      integer(0),
      integer(0),
      integer(0),
      0L,
      integer(0),
      integer(0),
      0L,
      integer(0),
      integer(0),
      integer(0),
      integer(0),
      integer(0),
      numeric(0)
    ),
    paste0(
      c(
        "n_obs_unmixed",
        "y_obs_unmixed",
        "y_smp_unmixed",
        "w_cohort_unmixed",
        "w_age_unmixed",
        "w_dose_unmixed",
        "w_loc_unmixed",
        "n_obs_mixed",
        "y_obs_mixed",
        "y_smp_mixed",
        "n_weights_mixed",
        "obs_bounds_mixed",
        "w_cohort_mixed",
        "w_age_mixed",
        "w_dose_mixed",
        "w_loc_mixed",
        "weights_mixed"
      ),
      "_",
      suffix
    )
  )
}

empty_stream_right <- make_empty_stream("right")
empty_stream_left <- make_empty_stream("left")

#' @title Predict coverage probabilities
#'
#' @description
#' Uses the output of `[sampling()]` and a target grid to generate
#' predicted coverage probabilities.
#'
#' @param object an object of class `imugap_fit` returned by `[sampling()]`.
#' @param target a prediction target: the output of `[create_target()]`, or a
#'   `[data.frame()]` of point populations to predict for (see
#'   `[canonicalize_target()]`), optionally grouped into weighted observations.
#' @param posterior_size optional single positive integer. When set, predict
#'   over only this many draws, taken from the end of each chain (the converged
#'   tail). Must be a multiple of the number of chains; a value that isn't is
#'   rounded up to the next multiple, with a warning. Must not exceed the number
#'   of draws in the fit (default: `NULL`, which uses every draw).
#' @param ... additional arguments (currently ignored).
#'
#' @details
#' The `[predict()]` method takes an `imugap_fit` object (typically the output of
#' `[sampling()]`) and a target (typically output from `[create_target()]`), and
#' generates predicted coverage probabilities for each observation in the target.
#'
#' A target works like the `observations` and `populations` used to fit a model: an
#' observation is one coverage to predict, and its point populations (each a single
#' location, cohort, age, and dose), with weights summing to 1, say how
#' the latent coverage combines into it. Predicting an age group is then a weighted
#' combination of point coverage, computed draw by draw, as when fitting
#' observations that combine populations. The predictions have one entry per
#' observation: its location, age range `[age_min, age_max)`, cohort (that of the
#' oldest age), and dose.
#'
#' The `[predict()]` method can be used to generate estimated coverage for any
#' location, cohort, or age considered within the bounds of the original
#' sampling fit. Particularly, this includes enclosing locations without specific
#' observation data, as long as those locations are *somewhere* in the
#' locations hierarchy.
#'
#' By default `predict()` uses every posterior draw in the fit. Supply
#' `posterior_size` to predict over a sub-sample taken from the end of each
#' chain; the standard `predict_sim` in the examples uses 100 draws. The
#' returned draws keep the per-chain structure (iterations x chains x targets).
#' When a sub-sample is taken `predict()` warns that it has not checked whether
#' those draws are adequate (chain mixing, effective sample size).
#'
#' @return an object of class `imugap_predict`, wrapping the 3D array of predicted
#'   draws (iterations x chains x observations) and a `[data.table()]` describing the
#'   observations, with columns `obs_c_id`, `loc_id`, `age_min`, `age_max`, `cohort`, and
#'   `dose` (and `obs_id`, if the target has one), in the order of the draws.
#'
#' @examplesIf interactive()
#' \donttest{
#' # Load the example fit and the data it was fitted to
#' data("fit_sim", package = "imuGAP")
#' data("locations_sim", package = "imuGAP")
#' data("populations_sim", package = "imuGAP")
#' locs <- canonicalize_locations(locations_sim)
#'
#' # Target coverage "now" at every location: a snapshot of ages 2 to 18, both
#' # doses. In snapshot mode `cohort` is the birth cohort of the oldest age; the
#' # latest time the fit covers every age puts the youngest age in the last
#' # modeled cohort, so the oldest age is `diff(range(ages))` cohorts earlier.
#' ages <- 2:18
#' reference_cohort <- max(populations_sim$cohort) - diff(range(ages))
#' target_sim <- create_target(
#'   location = locs$loc_id,
#'   age_min = ages,
#'   cohort = reference_cohort,
#'   dose = c(1, 2),
#'   mode = "snapshot"
#' )
#'
#' # The standard `predict_sim`: predictions over 100 posterior draws
#' predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)
#'
#' # Predict an age group: one coverage for ages 5 to 10 (the half-open range
#' # [5, 11)), combining those point populations with uniform weights
#' group_target <- create_target(
#'   location = "State", age_min = 5, age_max = 11, cohort = 12, dose = 2
#' )
#' predict(fit_sim, target = group_target, posterior_size = 100)
#' }
#'
#' @export
#' @importFrom data.table as.data.table copy data.table
predict.imugap_fit <- function(
  object,
  target = NULL,
  posterior_size = NULL,
  ...
) {
  stop_fmt_if(
    !inherits(object, "imugap_fit"),
    ERR_NOT_IMUGAP_FIT,
    name = "object"
  )

  raw_fit <- object$raw_fit

  # Posterior draws as a 3D array: iterations x chains x parameters.
  draws_array <- backend_draws_array(raw_fit)
  draws_sub <- subset_draws_tail(draws_array, posterior_size)
  n_keep <- dim(draws_sub)[1]
  n_chains <- dim(draws_sub)[2]

  # Stan model name for generated quantities (required by cmdstanr)
  model_name <- object$settings$model_name

  # Flatten to the 2D draws matrix gqs expects (rows = draws, cols = params).
  draws_mat <- apply(draws_sub, 3L, c)

  target <- canonicalize_target(target, object)
  obs <- target_observations(target)

  # Stan streams: observations of a single population are "unmixed", those combining
  # several (weighted) populations are "mixed"; `p_obs` returns the unmixed, then
  # the mixed, observations, each in `obs_c_id` order
  target_stream <- as_stan_arrays(slice_weights(
    target,
    obs[, list(obs_c_id, positive = 0L, sample_n = 1L)],
    "uncensored"
  ))
  rows_per_obs <- tabulate(target$obs_c_id, nbins = nrow(obs))
  stan_order <- c(which(rows_per_obs == 1L), which(rows_per_obs > 1L))

  dose_schedule <- object$settings$imugap_opts$dose_schedule
  target_sched <- build_interval_schedule(
    dose_schedule,
    target$age
  )

  # Update the data object for prediction mode
  dat_stan <- ensure_layer_qr(object$data)
  updates <- c(
    list(n_yr = length(target_sched$age_to_interval_map)),
    target_sched,
    target_stream,
    empty_stream_right,
    empty_stream_left,
    list(predict_mode = 1L, compute_log_lik = 0L)
  )
  dat_stan[names(updates)] <- updates
  draws_mat <- ensure_draws_parameters(draws_mat, dat_stan)
  raw_fit <- ensure_current_stanmodel(raw_fit, model_name = model_name)

  # Predicted coverage via the backend's generated-quantities run, reshaped to
  # iterations x chains x targets so the per-chain structure is preserved.
  p_obs_mat <- backend_generate_quantities(
    raw_fit,
    dat_stan,
    draws_mat,
    "p_obs",
    model_name = model_name
  )
  p_obs_draws <- array(p_obs_mat, dim = c(n_keep, n_chains, ncol(p_obs_mat)))
  p_obs_draws <- p_obs_draws[
    seq_len(n_keep),
    seq_len(n_chains),
    order(stan_order),
    drop = FALSE
  ]

  structure(
    list(
      draws = p_obs_draws,
      target = obs
    ),
    class = "imugap_predict"
  )
}

#' @title Summarize coverage predictions
#'
#' @description
#' Summarizes predicted coverage probabilities from an `imugap_predict` object
#' by location, cohort, age, and dose for the requested quantiles.
#'
#' @param object an object of class `imugap_predict` returned by `[predict()]`.
#' @param probs numeric vector of probabilities/quantiles to compute
#'   (default: `c(0.025, 0.5, 0.975)`).
#' @param ... additional arguments (currently ignored).
#'
#' @return a `[data.table()]`, containing target population parameters, posterior mean
#'   coverage (`mean`), and the requested quantiles (e.g. `q2.5`, `q50`, `q97.5`).
#'
#' @examples
#' # Generate example prediction object
#' data("fit_sim", package = "imuGAP")
#' target <- create_target(
#'   location = "State",
#'   age_min = 2:18,
#'   cohort = 12,
#'   dose = c(1, 2),
#'   mode = "snapshot"
#' )
#' predict_sim <- predict(fit_sim, target = target, posterior_size = 20)
#'
#' # Summarize coverage predictions
#' summary(predict_sim)
#'
#' # Summarize with custom quantiles
#' summary(predict_sim, probs = c(0.1, 0.5, 0.9))
#'
#' @method summary imugap_predict
#' @export
#' @importFrom stats quantile
summary.imugap_predict <- function(object, probs = c(0.025, 0.5, 0.975), ...) {
  stop_fmt_if(
    !inherits(object, "imugap_predict"),
    ERR_NOT_IMUGAP_PREDICT,
    name = "object"
  )

  draws <- object$draws
  target <- data.table::copy(object$target)

  if (nrow(target) == 0L || length(draws) == 0L) {
    quantile_names <- sprintf("q%g", probs * 100)
    quantile_names <- gsub("\\.", "_", quantile_names)
    stats_dt <- as.data.table(matrix(
      numeric(0),
      nrow = 0,
      ncol = 1L + length(probs),
      dimnames = list(NULL, c("mean", quantile_names))
    ))
    return(cbind(target, stats_dt))
  }

  if (length(dim(draws)) == 3L) {
    mean_vals <- colMeans(draws, dims = 2L)
    quantiles <- t(apply(
      draws,
      3L,
      stats::quantile,
      probs = probs,
      na.rm = TRUE
    ))
  } else if (length(dim(draws)) == 2L) {
    mean_vals <- colMeans(draws)
    quantiles <- t(apply(
      draws,
      2L,
      stats::quantile,
      probs = probs,
      na.rm = TRUE
    ))
  } else {
    mean_vals <- mean(draws, na.rm = TRUE)
    quantiles <- matrix(
      stats::quantile(draws, probs = probs, na.rm = TRUE),
      nrow = 1
    )
  }

  # Format column names for the quantiles
  quantile_names <- sprintf("q%g", probs * 100)
  quantile_names <- gsub("\\.", "_", quantile_names)
  colnames(quantiles) <- quantile_names

  stats_dt <- data.table::data.table(
    mean = mean_vals,
    quantiles
  )

  res_dt <- cbind(target, stats_dt)
  res_dt[]
}

#' @title Subset coverage predictions
#'
#' @description
#' Subsets predicted coverage draws by target metadata (variables), iterations,
#' and chains.
#'
#' @param x an object of class `imugap_predict` returned by `[predict()]`.
#' @param subset logical expression indicating which target variables to keep.
#'   Evaluated in the context of the `target` metadata `[data.table()]`.
#' @param iteration numeric, integer, or logical vector of iterations to keep.
#' @param chain numeric, integer, or logical vector of chains to keep.
#' @param ... additional arguments (currently ignored).
#'
#' @return an object of class `imugap_predict`, subsetted with corresponding `draws`
#'   and `target` metadata.
#'
#' @examples
#' # Generate example prediction object
#' data("fit_sim", package = "imuGAP")
#' target <- create_target(
#'   location = "State",
#'   age_min = 2:18,
#'   cohort = 12,
#'   dose = c(1, 2),
#'   mode = "snapshot"
#' )
#' predict_sim <- predict(fit_sim, target = target, posterior_size = 20)
#'
#' # Subset predictions by target metadata
#' subset(predict_sim, dose == 2)
#'
#' # Subset predictions by iteration and chain
#' subset(predict_sim, iteration = 1:5, chain = 1)
#'
#' @export
subset.imugap_predict <- function(x, subset, iteration, chain, ...) {
  stop_fmt_if(
    !inherits(x, "imugap_predict"),
    ERR_NOT_IMUGAP_PREDICT,
    name = "x"
  )

  # Subset variables (columns/third dimension) using the metadata
  r <- if (missing(subset)) {
    rep_len(TRUE, nrow(x$target))
  } else {
    e <- substitute(subset)
    r <- eval(e, x$target, parent.frame())
    stop_fmt_if(!is.logical(r), ERR_SUBSET_NOT_LOGICAL)
    r & !is.na(r)
  }

  # Subset iterations and chains
  iter_idx <- if (missing(iteration)) seq_len(dim(x$draws)[1]) else iteration
  chain_idx <- if (missing(chain)) seq_len(dim(x$draws)[2]) else chain

  new_draws <- x$draws[iter_idx, chain_idx, r, drop = FALSE]
  new_target <- x$target[r, ]

  structure(
    list(
      draws = new_draws,
      target = new_target
    ),
    class = "imugap_predict"
  )
}

#' @title Convert coverage predictions to a data.frame
#'
#' @description
#' Converts the 3D draws array of an `imugap_predict` object into a long-format
#' `data.frame` containing `iteration`, `chain`, target metadata, and a
#' `coverage` column.
#'
#' @param x an object of class `imugap_predict` returned by `[predict()]`.
#' @param row.names `NULL` or a character vector giving the row names for the
#'   data frame.
#' @param optional logical scalar; make setting row and column names optional?
#'   (default: `FALSE`).
#' @param ... additional arguments (currently ignored).
#'
#' @return a `[data.table()]`, with columns `iteration`, `chain`, the target metadata
#'   columns, and `coverage`.
#'
#' @examples
#' # Generate example prediction object
#' data("fit_sim", package = "imuGAP")
#' target <- create_target(
#'   location = "State",
#'   age_min = 2:18,
#'   cohort = 12,
#'   dose = c(1, 2),
#'   mode = "snapshot"
#' )
#' predict_sim <- predict(fit_sim, target = target, posterior_size = 20)
#'
#' # Convert predictions to a data.frame/data.table
#' df <- as.data.frame(predict_sim)
#' head(df)
#'
#' @export
as.data.frame.imugap_predict <- function(
  x,
  row.names = NULL, # nolint
  optional = FALSE,
  ...
) {
  stop_fmt_if(
    !inherits(x, "imugap_predict"),
    ERR_NOT_IMUGAP_PREDICT,
    name = "x"
  )

  dims <- dim(x$draws)
  dim_i <- dims[1]
  dim_c <- dims[2]
  dim_v <- dims[3]

  iter_vals <- seq_len(dim_i)
  chain_vals <- seq_len(dim_c)

  iterations <- rep(iter_vals, times = dim_c * dim_v)
  chains <- rep(rep(chain_vals, each = dim_i), times = dim_v)
  coverage <- as.vector(x$draws)

  target_rep <- data.table::copy(x$target)
  target_rep <- target_rep[rep(seq_len(dim_v), each = dim_i * dim_c), ]

  res <- data.table::data.table(
    iteration = iterations,
    chain = chains,
    target_rep,
    coverage = coverage
  )

  res[]
}

# plain-language descriptions of the model name elements, used by `print.imugap_fit()`
time_desc_map <- c(bspline = "B-spline over birth cohorts")
offsets_desc_map <- c(
  static = "static (one offset per location, constant dose uptake rates)"
)
guesser_desc_map <- c(
  zero = "zero shift",
  taylor2 = "second-order Taylor expansion",
  taylor4 = "fourth-order Taylor expansion",
  pade = "Pade [1/1] rational approximation",
  asymptotic = "variance-scaled asymptotic expansion",
  conditioned = "piecewise conditioned approximation"
)
solver_desc_map <- c(
  direct = "none (the proposal is used as is)",
  halley2 = "two Halley iterations",
  newton2 = "two Newton-Raphson iterations",
  builtin = "Stan's `algebra_solver` (Powell hybrid)",
  halley10 = "ten Halley iterations"
)

#' @title Describe the elements of a fitted model's name
#'
#' @description
#' Translates the components of a concrete model (temporal basis, offset structure,
#' aggregation proposal, solver, and link) into lines of text.
#'
#' @param model_name character string; the concrete compiled Stan model name.
#' @param opts an object of class `imugap_options` used for the fit.
#'
#' @return a character vector, one element per line of output, or `NULL` if the options
#'   were not stored with the fit.
#'
#' @keywords internal
#' @noRd
describe_model <- function(model_name, opts) {
  if (is.null(opts)) {
    return(NULL)
  }
  element <- function(label, desc, key) {
    sprintf("  %-22s%s ['%s']", label, desc[[key]], key)
  }
  # single-location models have no offsets, and so nothing to aggregate
  hierarchy <- if (grepl("_single_", model_name, fixed = TRUE)) {
    "  Location offsets:     none (single location, no aggregation correction)"
  } else {
    c(
      element("Offsets and uptake:", offsets_desc_map, opts$offsets),
      element("Aggregation proposal:", guesser_desc_map, opts$guesser),
      element("Aggregation solver:", solver_desc_map, opts$solver)
    )
  }
  c(
    sprintf("Inference for Stan model: %s.", model_name),
    element("Time structure:", time_desc_map, opts$time),
    hierarchy,
    sprintf("  %-22s%s", "Link:", opts$link),
    ""
  )
}

#' @title Print an imuGAP model fit
#'
#' @description
#' Prints a concise summary of an `imugap_fit` object, including the location
#' hierarchy dimensions, observation counts, an explanation of the elements of the
#' fitted model's name, and MCMC parameter summaries for core structural parameters.
#'
#' @param x an object of class `imugap_fit` returned by `[sampling()]`.
#' @param pars character vector; parameter names to display (default: `NULL`,
#'   which excludes high-dimensional latent/offset/pointwise vectors and log
#'   posterior density, i.e. `'z_layer'`, `'raw_phi_root'`, `'raw_phi_mat'`,
#'   `'off_layer'`, `'mu_offset'`, `'p_obs'`, `'log_lik'`, and `'lp__'`). Pass
#'   `"all"` to display all parameters.
#' @param ... additional arguments passed to the underlying backend print method.
#'
#' @return invisibly returns `x`.
#'
#' @examples
#' data("fit_sim", package = "imuGAP")
#' print(fit_sim)
#'
#' @export
#' @autoglobal
print.imugap_fit <- function(x, pars = NULL, ...) {
  stop_fmt_if(!inherits(x, "imugap_fit"), ERR_NOT_IMUGAP_FIT, name = "x")

  n_locs <- if (!is.null(x$locations)) nrow(x$locations) else NA_integer_
  n_layers <- if (!is.null(x$locations) && "layer" %in% names(x$locations)) {
    max(x$locations$layer)
  } else {
    NA_integer_
  }
  root_loc <- if (
    !is.null(x$locations) && "parent_id" %in% names(x$locations)
  ) {
    x$locations[is.na(parent_id), loc_id]
  } else {
    NULL
  }

  u_unmix <- if (is.null(x$data$n_obs_unmixed_uncensored)) {
    0L
  } else {
    x$data$n_obs_unmixed_uncensored
  }
  u_mix <- if (is.null(x$data$n_obs_mixed_uncensored)) {
    0L
  } else {
    x$data$n_obs_mixed_uncensored
  }
  c_unmix <- if (is.null(x$data$n_obs_unmixed_right)) {
    0L
  } else {
    x$data$n_obs_unmixed_right
  }
  c_mix <- if (is.null(x$data$n_obs_mixed_right)) {
    0L
  } else {
    x$data$n_obs_mixed_right
  }

  l_unmix <- if (is.null(x$data$n_obs_unmixed_left)) {
    0L
  } else {
    x$data$n_obs_unmixed_left
  }
  l_mix <- if (is.null(x$data$n_obs_mixed_left)) {
    0L
  } else {
    x$data$n_obs_mixed_left
  }

  n_obs_uncensored <- u_unmix + u_mix
  n_obs_censored <- c_unmix + c_mix
  n_obs_left <- l_unmix + l_mix
  n_obs_total <- n_obs_uncensored + n_obs_censored + n_obs_left

  cat("An imuGAP model fit (`imugap_fit`):\n")
  if (!is.na(n_locs)) {
    root_str <- if (length(root_loc) == 1L) {
      sprintf(" (root: '%s')", root_loc)
    } else {
      ""
    }
    cat(sprintf(
      "  Hierarchy:    %d locations across %d layer%s%s\n",
      n_locs,
      n_layers,
      if (n_layers == 1L) "" else "s",
      root_str
    ))
  }
  if (!is.null(x$data)) {
    cat(sprintf(
      paste0(
        "  Observations: %d total (%d uncensored, %d left-censored, ",
        "%d right-censored)\n"
      ),
      n_obs_total,
      n_obs_uncensored,
      n_obs_left,
      n_obs_censored
    ))
  }
  cat("\n")

  raw_fit <- x$raw_fit
  if (!is.null(raw_fit)) {
    excluded_default <- c(
      "z_layer",
      "raw_phi_root",
      "raw_phi_mat",
      "off_layer",
      "mu_offset",
      "p_obs",
      "log_lik",
      "lp__"
    )
    omitted <- character(0)
    if (identical(pars, "all")) {
      pars <- NULL
    } else if (is.null(pars)) {
      all_pars <- if (inherits(raw_fit, "stanfit")) {
        if (!is.null(raw_fit@sim$pars_oi)) {
          raw_fit@sim$pars_oi
        } else {
          raw_fit@model_pars
        }
      } else if (inherits(raw_fit, "CmdStanMCMC")) {
        tryCatch(raw_fit$metadata()$stan_variables, error = function(e) NULL)
      } else {
        NULL
      }
      if (!is.null(all_pars)) {
        omitted <- intersect(all_pars, excluded_default)
        pars <- setdiff(all_pars, excluded_default)
      }
    }
    model_desc <- describe_model(x$settings$model_name, x$settings$imugap_opts)
    if (inherits(raw_fit, "stanfit")) {
      dots <- list(...)
      if (is.null(dots$probs)) {
        dots$probs <- c(0.025, 0.5, 0.975)
      }
      if (!is.null(pars) && length(pars) > 0L) {
        if (!is.null(raw_fit@sim$pars_oi)) {
          pars <- intersect(pars, raw_fit@sim$pars_oi)
        }
        if (length(pars) > 0L) {
          dots$pars <- pars
        }
      }
      # the backend names the model on one line; replace it with the explanation
      out <- utils::capture.output(do.call(print, c(list(raw_fit), dots)))
      header <- startsWith(out, "Inference for Stan model:")
      if (!is.null(model_desc)) {
        out[header] <- paste(model_desc, collapse = "\n")
      }
      cat(out, sep = "\n")
    } else {
      cat(model_desc, sep = "\n")
      if (!inherits(raw_fit, "CmdStanMCMC")) {
        print(raw_fit, ...)
      } else if (!is.null(pars) && length(pars) > 0L) {
        raw_fit$print(variables = pars, ...)
      } else {
        raw_fit$print(...)
      }
    }
    if (length(omitted) > 0L) {
      cat(sprintf(
        "\nOmitting %s; pass `pars = \"all\"` or `pars = c(...)` to display.\n",
        paste(omitted, collapse = ", ")
      ))
    }
  }

  invisible(x)
}

#' @title Print coverage predictions
#'
#' @description
#' Prints a concise summary of an `imugap_predict` object, including target grid
#' dimensions and posterior draw dimensions.
#'
#' @param x an object of class `imugap_predict` returned by `[predict()]`.
#' @param ... additional arguments (currently ignored).
#'
#' @return invisibly returns `x`.
#'
#' @examples
#' data("fit_sim", package = "imuGAP")
#' target <- create_target(
#'   location = "State",
#'   age_min = 2:18,
#'   cohort = 12,
#'   dose = c(1, 2),
#'   mode = "snapshot"
#' )
#' predict_sim <- predict(fit_sim, target = target, posterior_size = 20)
#' print(predict_sim)
#'
#' @export
#' @autoglobal
print.imugap_predict <- function(x, ...) {
  stop_fmt_if(
    !inherits(x, "imugap_predict"),
    ERR_NOT_IMUGAP_PREDICT,
    name = "x"
  )

  dims <- dim(x$draws)
  n_draws <- if (length(dims) == 3L) {
    dims[1L] * dims[2L]
  } else if (length(dims) == 2L) {
    dims[1L]
  } else {
    length(x$draws)
  }
  n_chains <- if (length(dims) == 3L) dims[2L] else 1L
  n_iter <- if (length(dims) == 3L) dims[1L] else n_draws
  n_targets <- if (!is.null(x$target)) {
    nrow(x$target)
  } else if (length(dims) >= 3L) {
    dims[3L]
  } else {
    NA_integer_
  }

  cat("An imuGAP predictions object (`imugap_predict`):\n")
  if (!is.na(n_targets)) {
    n_locs <- if (!is.null(x$target$loc_id)) {
      data.table::uniqueN(x$target$loc_id)
    } else {
      NA_integer_
    }
    loc_str <- if (!is.na(n_locs)) {
      sprintf(" across %d location%s", n_locs, if (n_locs == 1L) "" else "s")
    } else {
      ""
    }
    cat(sprintf(
      "  Targets:   %d target observation%s%s\n",
      n_targets,
      if (n_targets == 1L) "" else "s",
      loc_str
    ))
  }
  if (length(dims) == 3L) {
    cat(sprintf(
      "  Posterior: %d draws (%d chain%s x %d iteration%s)\n",
      n_draws,
      n_chains,
      if (n_chains == 1L) "" else "s",
      n_iter,
      if (n_iter == 1L) "" else "s"
    ))
  } else {
    cat(sprintf(
      "  Posterior: %d draw%s\n",
      n_draws,
      if (n_draws == 1L) "" else "s"
    ))
  }
  cat(
    "\nUse summary() to compute quantiles or as.data.frame() to convert to a long table.\n"
  )

  invisible(x)
}

#' @title Compute hierarchical saturation probabilities and link parameters
#'
#' @description
#' Computes posterior draws of the link-scale parameters or coverage probabilities
#' (\eqn{\phi}) across cohorts and locations from an `[imugap_fit]` object.
#'
#' @details
#' In multi-layer models, `sampling()` retains orthonormalized spatial offsets (`off_layer`)
#' and parent aggregation shifts (`mu_offset`) while omitting the full unrolled
#' parameter matrix (`raw_phi_mat`) by default to conserve memory. `compute_phi()`
#' reconstructs the complete link-scale and probability profiles across the location hierarchy:
#' \deqn{\eta_{l, t} = \eta_{\text{parent}(l), t} + \mu_{\text{parent}(l), t} + \delta_l}
#' \deqn{\phi_{l, t} = g^{-1}(\eta_{l, t})}
#' where \eqn{g^{-1}} is the configured inverse-link function (e.g. logit or probit).
#'
#' @param object an object of class `imugap_fit` returned by `[sampling()]`.
#' @param link_scale logical scalar; return link-scale parameters (\eqn{\eta}) instead of
#'   probabilities (\eqn{\phi})? (default: `FALSE`).
#' @param posterior_size integer scalar; optional number of posterior draws to retain from the
#'   tail of each chain (default: `NULL`, keeping all draws).
#' @param ... additional arguments (currently ignored).
#'
#' @return a 3D numeric array with dimensions `c(draw, cohort, location)` containing the
#'   reconstructed posterior draws.
#'
#' @examplesIf interactive()
#' \donttest{
#' data("fit_sim", package = "imuGAP")
#' phi_draws <- compute_phi(fit_sim, posterior_size = 10)
#' dim(phi_draws)
#' }
#'
#' @autoglobal
#' @export
compute_phi <- function(
  object,
  link_scale = FALSE,
  posterior_size = NULL,
  ...
) {
  stop_fmt_if(
    !inherits(object, "imugap_fit"),
    ERR_NOT_IMUGAP_FIT,
    name = "object"
  )

  raw_fit <- object$raw_fit
  draws_array <- flexstanr::backend_draws_array(raw_fit)
  draws_sub <- subset_draws_tail(draws_array, posterior_size)
  draws_mat <- apply(draws_sub, 3L, c)
  n_draws <- nrow(draws_mat)

  dat_stan <- object$data
  n_cohort <- dat_stan$n_cohort
  link <- object$settings$imugap_opts$link
  inv_link_fn <- if (identical(link, "probit")) stats::pnorm else stats::plogis

  # Baseline root link vector across draws and cohorts (n_draws x n_cohort)
  beta_cols <- paste0("beta_bs[", seq_len(dat_stan$k_bs), "]")
  beta_mat <- draws_mat[, beta_cols, drop = FALSE]
  raw_phi_root <- beta_mat %*% t(dat_stan$bs)

  # Direct return for single-layer hierarchy
  if (is.null(dat_stan$n_layers)) {
    eta_array <- array(
      raw_phi_root,
      dim = c(n_draws, n_cohort, 1L),
      dimnames = list(
        draw = seq_len(n_draws),
        cohort = seq_len(n_cohort),
        location = object$locations$loc_id
      )
    )
    return(if (isTRUE(link_scale)) eta_array else inv_link_fn(eta_array))
  }

  n_locs <- dat_stan$n_locs
  n_parent_locs <- dat_stan$n_parent_locs
  parent_loc_id <- as.vector(dat_stan$parent_loc_id)
  starts <- as.integer(dat_stan$parent_child_starts)
  ends <- c(starts[-1L] - 1L, n_locs)

  loc_names <- object$locations$loc_id
  dim_names <- list(
    draw = seq_len(n_draws),
    cohort = seq_len(n_cohort),
    location = loc_names
  )

  eta_array <- array(
    0.0,
    dim = c(n_draws, n_cohort, n_locs),
    dimnames = dim_names
  )
  eta_array[seq_len(n_draws), seq_len(n_cohort), 1L] <- raw_phi_root

  for (p in seq_len(n_parent_locs)) {
    pid <- parent_loc_id[p]
    st <- starts[p]
    en <- ends[p]

    eta_parent <- eta_array[seq_len(n_draws), seq_len(n_cohort), pid]
    mu_cols <- paste0("mu_offset[", seq_len(n_cohort), ",", p, "]")
    mu_p <- if (all(mu_cols %in% colnames(draws_mat))) {
      draws_mat[, mu_cols, drop = FALSE]
    } else {
      matrix(0.0, nrow = n_draws, ncol = n_cohort)
    }
    parent_shifted <- eta_parent + mu_p

    for (l in st:en) {
      off_col <- paste0("off_layer[", l - 1L, "]")
      off_l <- draws_mat[, off_col]
      # Broadcast off_l across cohorts (n_draws x n_cohort)
      eta_array[seq_len(n_draws), seq_len(n_cohort), l] <- sweep(
        parent_shifted,
        1L,
        off_l,
        "+"
      )
    }
  }

  if (isTRUE(link_scale)) {
    return(eta_array)
  }

  inv_link_fn(eta_array)
}

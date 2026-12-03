solver_type_map <- c(
  direct = 1L,
  halley2 = 2L,
  newton2 = 3L,
  builtin = 4L,
  halley10 = 5L
)

guess_type_map <- c(
  zero = 1L,
  taylor2 = 2L,
  taylor4 = 3L,
  pade = 4L,
  asymptotic = 5L,
  conditioned = 6L
)


#' @title Resolve and assemble concrete Stan model name from options
#'
#' @description
#' Emits the concrete Stan model name along with parsed model components from
#' validated model options.
#'
#' @details
#' Dynamic resolution of `"auto"` values:
#' - `link = "auto"`: Supported in [imugap_options()] as the default setting. Specifying
#'   `link = "auto"` defers concrete model lookup by setting `model_name = "auto"` and
#'   `is_dispatch = TRUE`. Resolution occurs dynamically inside [sampling()] via
#'   `resolve_link_auto()`, which evaluates empirical data characteristics (boundary
#'   saturation, zero-count incidence, partition sizes, and cohort x parent spatial
#'   dispersion in logit space) to select `"logit"` or `"probit"`.
#' - `guesser = "auto"`: Supported in [imugap_options()] as the default setting. If `link`
#'   is concrete (`"logit"` or `"probit"`), resolves statically during options creation
#'   to `"taylor2"` for logit and `"pade"` for probit. If `link = "auto"`, defaults
#'   provisionally to `"taylor2"` and is dynamically re-resolved in [sampling()] once the
#'   concrete link function has been decided.
#'
#' @param time character string; temporal component specification. Options include `"bspline"`.
#' @param offsets character string; spatial offset component specification. Options include
#'   `"static"`.
#' @param solver character string; rootfinder solver method. Options include `"halley2"`,
#'   `"direct"`, `"newton2"`, `"builtin"`, and `"halley10"`.
#' @param link character string; link function formulation. Options include `"auto"` (deferred
#'   to [sampling()]), `"logit"`, and `"probit"`.
#' @param guesser character string; initial guesser method. Options include `"auto"` (resolving to
#'   `"taylor2"` for `"logit"` and `"pade"` for `"probit"`), `"zero"`, `"taylor2"`, `"taylor4"`,
#'   `"pade"`, `"asymptotic"`, and `"conditioned"`.
#'
#' @return a named list, containing:
#'   - `model_name`: character string of the concrete compiled Stan model.
#'   - `time`: character string temporal basis (`"bspline"`).
#'   - `offsets`: character string spatial offset type (`"static"`).
#'   - `guesser`: character string resolved initial guesser method.
#'   - `guesser_module`: character string guesser module (`"taylor2"`, `"pade"`, or `"dispatch"`).
#'   - `guess_type`: integer guesser code (1L..6L).
#'   - `solver`: character string rootfinder method (`"halley2"`, `"direct"`, etc.).
#'   - `solver_module`: character string solver module (`"halley2"`, or `"dispatch"`).
#'   - `solver_type`: integer solver code (1L..5L).
#'   - `link`: character string link formulation (`"logit"` or `"probit"`).
#'   - `is_dispatch`: logical scalar indicating whether dynamic solver and guesser dispatch is
#'     active.
#'
#' @keywords internal
#' @noRd
resolve_model_name <- function(
  time,
  offsets,
  solver,
  link,
  guesser
) {
  if (identical(link, "auto")) {
    guess_code <- if (identical(guesser, "auto")) {
      NA_integer_
    } else {
      unname(guess_type_map[guesser])
    }
    solver_code <- unname(solver_type_map[solver])
    return(list(
      model_name = "auto",
      time = time,
      offsets = offsets,
      guesser = guesser,
      guesser_module = "dispatch",
      guess_type = guess_code,
      solver = solver,
      solver_module = if (identical(solver, "halley2")) {
        "halley2"
      } else {
        "dispatch"
      },
      solver_type = solver_code,
      link = "auto",
      is_dispatch = TRUE
    ))
  }

  resolved_guesser <- if (identical(guesser, "auto")) {
    if (identical(link, "probit")) "pade" else "taylor2"
  } else {
    guesser
  }

  solver_type <- unname(solver_type_map[solver])
  guess_type <- unname(guess_type_map[resolved_guesser])

  is_default_logit <- identical(link, "logit") &&
    identical(resolved_guesser, "taylor2")
  is_default_probit <- identical(link, "probit") &&
    identical(resolved_guesser, "pade")
  is_default_guesser <- is_default_logit || is_default_probit
  is_branchless <- identical(solver, "halley2") && is_default_guesser

  is_dispatch <- !is_branchless

  guesser_module <- if (is_branchless) resolved_guesser else "dispatch"
  solver_module <- if (is_branchless) solver else "dispatch"
  model_name <- sprintf(
    "%s_static_%s_%s_%s",
    time,
    guesser_module,
    solver_module,
    link
  )

  list(
    model_name = model_name,
    time = time,
    offsets = offsets,
    guesser = resolved_guesser,
    guesser_module = guesser_module,
    guess_type = guess_type,
    solver = solver,
    solver_module = solver_module,
    solver_type = solver_type,
    link = link,
    is_dispatch = is_dispatch
  )
}

#' @title Resolve execution model name based on location hierarchy depth
#'
#' @description
#' Adapts a concrete `imugap_options` specification (with link already resolved) to
#' the location hierarchy depth (single-layer vs. multi-layer). By naming convention,
#' single-layer models are `<time>_single_<link>`.
#'
#' @param imugap_opts an object of class `imugap_options` with a concrete link.
#' @param is_multilayer logical scalar; does the location hierarchy have two or more layers?
#'   (default: `TRUE`).
#'
#' @return a character string of the concrete compiled Stan model name.
#'
#' @keywords internal
#' @noRd
resolve_layer_model <- function(imugap_opts, is_multilayer = TRUE) {
  if (is_multilayer) {
    imugap_opts$model
  } else {
    sprintf("%s_single_%s", imugap_opts$time, imugap_opts$link)
  }
}

#' @title imuGAP Model Options
#'
#' @description
#' Configures model-side options for `imuGAP` estimation.
#'
#' @details
#' Options supporting dynamic `"auto"` resolution:
#' - `link`: Defaults to `"auto"`. When set to `"auto"`, the link function is deferred
#'   during options initialization and dynamically resolved at the beginning of
#'   [sampling()] via `resolve_link_auto()`. The selection evaluates empirical boundary
#'   saturation, zero-count degeneracy, and sample spatial standard deviations across
#'   cohort x parent location slices in logit space.
#' - `guesser`: Defaults to `"auto"`. When `link` is fixed, resolves immediately to
#'   `"taylor2"` for `"logit"` or `"pade"` for `"probit"`. When `link = "auto"`, it is
#'   dynamically updated in [sampling()] to match the resolved link.
#'
#' @param df single positive integer; degrees of freedom to use for the cohort B-spline
#'   basis expansion (default: 5L).
#' @param dose_schedule ascending integer vector of ages at which each dose `1..n`
#'   becomes eligible, in time steps (default: `c(1, 4)`, for a 2-dose vaccine with
#'   yearly steps; set it to match your unit).
#' @param compute_log_lik logical scalar; compute pointwise log-likelihood during
#'   sampling? (default: `FALSE`).
#' @param time character string specifying the temporal model component
#'   (default: `"bspline"`). Options include `"bspline"`.
#' @param offsets character string specifying the spatial offset model component
#'   (default: `"static"`). Options include `"static"`.
#' @param link character string specifying the link function formulation
#'   (default: `"auto"`). Options include `"auto"` (which dynamically evaluates
#'   boundary saturation, zero-count incidence, and spatial dispersion across cohorts
#'   and parent partitions), `"logit"`, and `"probit"`.
#' @param guesser character string specifying the initial shift guess method
#'   (default: `"auto"`). Options include `"auto"` (resolving to `"taylor2"` for `"logit"`
#'   and `"pade"` for `"probit"`), `"zero"`, `"taylor2"`, `"taylor4"`, `"pade"`,
#'   `"asymptotic"`, and `"conditioned"`.
#' @param solver character string specifying the rootfinder solver method
#'   (default: `"halley2"`). Options include `"halley2"`, `"newton2"`,
#'   `"builtin"`, `"halley10"`, and `"direct"` (experimental/benchmark-only:
#'   uses the raw `guesser` shift without iterative refinement, so piecewise
#'   guessers such as `"pade"` or `"conditioned"` are not smoothed by a
#'   rootfinder).
#' @examples
#' imugap_options()
#' imugap_options(dose_schedule = c(1, 3))
#' imugap_options(link = "probit", guesser = "pade", solver = "halley2")
#' imugap_options(link = "auto")
#'
#' @return an object of class `imugap_options`, wrapping a named list of model options.
#' @export
imugap_options <- function(
  df = 5L,
  dose_schedule = c(1, 4),
  compute_log_lik = FALSE,
  time = c("bspline"),
  offsets = c("static"),
  link = c("auto", "logit", "probit"),
  guesser = c(
    "auto",
    "zero",
    "taylor2",
    "taylor4",
    "pade",
    "asymptotic",
    "conditioned"
  ),
  solver = c("halley2", "direct", "newton2", "builtin", "halley10")
) {
  time <- match.arg(time)
  offsets <- match.arg(offsets)
  link <- match.arg(link)
  guesser <- match.arg(guesser)
  solver <- match.arg(solver)

  stop_fmt_if(
    identical(guesser, "pade") && !identical(link, "probit"),
    ERR_OPT_GUESSER_LINK,
    guesser = guesser,
    link = link
  )

  stop_fmt_if(length(df) != 1L, ERR_OPT_DF_SINGLE)
  df <- assert_positive_int(df, "df")

  dose_schedule <- assert_positive_int(dose_schedule, "dose_schedule")
  stop_fmt_if(
    is.unsorted(dose_schedule, strictly = TRUE),
    ERR_OPT_DOSE_SCHEDULE
  )

  stop_fmt_if(
    !is.logical(compute_log_lik) ||
      length(compute_log_lik) != 1L ||
      is.na(compute_log_lik),
    ERR_OPT_COMPUTE_LOG_LIK
  )

  resolved <- resolve_model_name(
    time = time,
    offsets = offsets,
    solver = solver,
    link = link,
    guesser = guesser
  )

  structure(
    list(
      df = df,
      dose_schedule = dose_schedule,
      compute_log_lik = compute_log_lik,
      time = resolved$time,
      offsets = resolved$offsets,
      link = resolved$link,
      model = resolved$model_name,
      guesser = resolved$guesser,
      guesser_module = resolved$guesser_module,
      guess_type = resolved$guess_type,
      solver = resolved$solver,
      solver_module = resolved$solver_module,
      solver_type = resolved$solver_type,
      is_dispatch = resolved$is_dispatch
    ),
    class = "imugap_options"
  )
}

#' @title Resolve link function automatically from input data characteristics
#'
#' @description
#' Evaluates empirical boundary saturation, zero-count incidence, partition sizes, and
#' sample spatial standard deviations across cohort x parent location slices in logit space
#' to dynamically select the optimal link function (`"logit"` or `"probit"`).
#'
#' @details
#' Dispersion calculation and sample combination:
#' For each parent location and birth cohort, child locations observed in that cohort have
#' smoothed empirical log-odds `eta = qlogis((pos + 0.5) / (n + 1.0))`. The sample standard
#' deviation across children in that slice (`sd(eta)`) captures within-partition spatial
#' dispersion while cohort temporal shifts cancel out. These sample standard deviations are
#' combined by computing the cohort-average sample standard deviation per parent (`mean_sd`),
#' yielding `max_sigma` (the maximum parent-level spatial dispersion), `mean_sigma` (the
#' overall average sample dispersion across slices), and `max_cell_sigma` (the maximum
#' single-slice sample standard deviation).
#'
#' @param observations a canonicalized observations `[data.table()]`.
#' @param populations a canonicalized populations `[data.table()]`.
#' @param locations a canonicalized locations `[data.table()]`.
#'
#' @return a named list, containing:
#'   - `link`: character string; resolved link function (`"logit"` or `"probit"`).
#'   - `reason`: character string; explanation for the selection.
#'   - `metrics`: named list of diagnostic numbers:
#'     - `boundary_rate`: numeric fraction of observations with coverage < 0.05 or > 0.95.
#'     - `has_degenerate`: logical scalar; any zero-count or full-count observations?
#'     - `mean_sigma`: average sample standard deviation across cohort x parent slices.
#'     - `max_sigma`: maximum cohort-averaged parent spatial dispersion.
#'     - `max_cell_sigma`: maximum individual cohort x parent slice sample standard deviation.
#'     - `mean_k_per_parent`: average partition size (children per parent node).
#'
#' @autoglobal
#' @keywords internal
#' @noRd
resolve_link_auto <- function(observations, populations, locations) {
  obs <- data.table::as.data.table(observations)
  pop <- data.table::as.data.table(populations)
  loc <- data.table::as.data.table(locations)

  p_emp <- obs$positive / obs$sample_n
  tau_bound <- mean(p_emp < 0.05 | p_emp > 0.95, na.rm = TRUE)
  has_degen <- any(obs$positive == 0L | obs$positive == obs$sample_n)

  # Extract weighted cohort and location mapping
  pop_map <- pop[,
    list(w = sum(weight)),
    by = list(obs_c_id, loc_id, cohort)
  ]
  obs_loc <- merge(
    obs[, list(obs_c_id, positive, sample_n)],
    pop_map,
    by = "obs_c_id"
  )

  # Aggregate weighted positive and sample size by location and cohort
  loc_cohort <- obs_loc[,
    list(pos = sum(positive * w), n = sum(sample_n * w)),
    by = list(loc_id, cohort)
  ]
  loc_cohort[, p_smooth := (pos + 0.5) / (n + 1.0)]
  loc_cohort[, eta := stats::qlogis(p_smooth)]

  has_parent <- "parent_id" %in% names(loc) && any(!is.na(loc$parent_id))
  if (has_parent) {
    loc_parent_map <- unique(loc[, list(loc_id, parent_id)])
    mean_k <- loc_parent_map[!is.na(parent_id), .N, by = parent_id][, mean(N)]
    loc_cohort <- merge(loc_cohort, loc_parent_map, by = "loc_id")
    loc_cohort_parent <- loc_cohort[!is.na(parent_id)]

    # Calculate sample standard deviation across child locations in logit space
    # for each cohort x parent location slice
    parent_cohort_stats <- loc_cohort_parent[,
      list(sd_eta = if (.N > 1L) stats::sd(eta) else NA_real_),
      by = list(parent_id, cohort)
    ]
    valid_stats <- parent_cohort_stats[!is.na(sd_eta)]

    if (nrow(valid_stats) > 0L) {
      # Combine cohort sample SDs per parent location (average across cohorts)
      parent_summary <- valid_stats[,
        list(
          mean_sd = mean(sd_eta),
          max_sd = max(sd_eta)
        ),
        by = parent_id
      ]
      mean_sigma <- mean(valid_stats$sd_eta)
      max_sigma <- max(parent_summary$mean_sd)
      max_cell_sigma <- max(valid_stats$sd_eta)
    } else {
      mean_sigma <- 0.0
      max_sigma <- 0.0
      max_cell_sigma <- 0.0
    }
  } else {
    mean_sigma <- 0.0
    max_sigma <- 0.0
    max_cell_sigma <- 0.0
    mean_k <- 1.0
  }

  if (has_degen) {
    resolved_link <- "logit"
    reason <- "zero or full-count observations present (avoids probit tail gradient divergence)"
  } else if (tau_bound > 0.05) {
    resolved_link <- "logit"
    reason <- sprintf(
      "boundary saturation rate (%.1f%%) exceeds 5%% threshold",
      tau_bound * 100
    )
  } else if (max_sigma > 0.70) {
    resolved_link <- "logit"
    reason <- sprintf(
      "maximum parent spatial dispersion (%.2f) exceeds 0.70 threshold",
      max_sigma
    )
  } else if (mean_k < 20.0) {
    resolved_link <- "logit"
    reason <- sprintf(
      "average subpopulation partition size (%.1f) is below 20 (logit achieves higher ESS/sec)",
      mean_k
    )
  } else {
    resolved_link <- "probit"
    reason <- sprintf(
      "wide partitions (K = %.1f), mild dispersion (sigma = %.2f), and interior rates favor probit",
      mean_k,
      max_sigma
    )
  }

  list(
    link = resolved_link,
    reason = reason,
    metrics = list(
      boundary_rate = tau_bound,
      has_degenerate = has_degen,
      mean_sigma = mean_sigma,
      max_sigma = max_sigma,
      max_cell_sigma = max_cell_sigma,
      mean_k_per_parent = mean_k
    )
  )
}

#' @title Update imuGAP options with concrete resolved settings
#' @description
#' Re-resolves concrete model configuration when dynamically resolving `link = "auto"`.
#' @param imugap_opts an object of class `imugap_options`.
#' @param link character string; resolved link function (`"logit"` or `"probit"`).
#' @param diagnostics optional named list of auto-link diagnostics.
#' @return an updated `imugap_options` object.
#' @keywords internal
#' @noRd
update_imugap_options <- function(imugap_opts, link, diagnostics = NULL) {
  stop_fmt_if(!inherits(imugap_opts, "imugap_options"), ERR_IMUGAP_OPTS_CLASS)

  resolved <- resolve_model_name(
    time = imugap_opts$time,
    offsets = imugap_opts$offsets,
    solver = imugap_opts$solver,
    link = link,
    guesser = imugap_opts$guesser
  )

  imugap_opts$link_requested <- imugap_opts$link
  imugap_opts$link <- resolved$link
  imugap_opts$model <- resolved$model_name
  imugap_opts$guesser <- resolved$guesser
  imugap_opts$guesser_module <- resolved$guesser_module
  imugap_opts$guess_type <- resolved$guess_type
  imugap_opts$solver <- resolved$solver
  imugap_opts$solver_module <- resolved$solver_module
  imugap_opts$solver_type <- resolved$solver_type
  imugap_opts$is_dispatch <- resolved$is_dispatch
  imugap_opts$auto_link_diagnostics <- diagnostics

  imugap_opts
}

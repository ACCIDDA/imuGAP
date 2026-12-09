# Observation-series helpers, shared by the `imuGAP` vignettes and demos (and
# available to users), for comparing a latent coverage process with the
# observed data.
#
# An observation's fixed elements are its populations rows (locations, ages,
# doses, and weights) relative to its earliest birth cohort. Observations with
# identical fixed elements form a series (e.g. one survey repeated for
# successive cohorts). These helpers:
#
# - `observation_series()`: assign each observation to a series;
# - `create_series_target()`: build a prediction target that replicates each
#   series' fixed elements over every cohort in the range where that series is
#   observed (filling any gaps);
# - `summarise_series()`: combine coverage on that target (posterior
#   predictions, or a table of known coverage) into the expected value of each
#   series at each cohort, using the observation weights;
# - `compare_series()`: pair those expected values with the observations, as
#   input for `plot_series_comparison()` (in `plots.R`).
#
# These functions are deliberately *not* part of the package API. They need
# only 'data.table'; attach it (via `library()`) before sourcing this file:
#
#   source(system.file(
#     "helpers", "observation_series.R", package = "imuGAP"
#   ))

#' Assign observations to series of identical fixed elements
#'
#' @param populations canonical populations (from `canonicalize_populations()`).
#'
#' @return a `data.table` with one row per observation, with columns
#'   `obs_c_id`, `series` (an integer series ID, in order of first appearance),
#'   `cohort_ref` (the observation's earliest birth cohort), and series
#'   descriptors: `loc_id` (locations joined with '+'), `dose` (doses joined
#'   with '+'), `age_min`, `age_max`, `span` (the number of cohorts after
#'   `cohort_ref` the observation covers), and `mid` (the weighted mean cohort
#'   offset, locating the observation on a cohort axis).
observation_series <- function(populations) {
  rows <- series_rows(populations)
  info <- rows[,
    .(
      loc_id = paste(sort(unique(loc_id)), collapse = "+"),
      dose = paste(sort(unique(dose)), collapse = "+"),
      age_min = min(age),
      age_max = max(age),
      span = max(offset),
      mid = sum(weight * offset) / sum(weight)
    ),
    by = series
  ]
  unique(rows[, .(obs_c_id, series, cohort_ref)])[info, on = .(series)][]
}

#' Build a prediction target replicating each series over its cohort range
#'
#' @param populations canonical populations (from `canonicalize_populations()`).
#'
#' @return a `data.table` target for `predict()`, with columns `loc_id`,
#'   `cohort`, `age`, and `dose`, plus `series`, `cohort_ref` (the replicated
#'   observation's earliest cohort), and `series_weight` (the observation
#'   weight of the row). One block of rows per series and `cohort_ref`, for
#'   every `cohort_ref` from the series' first to last observed cohort. Each
#'   block copies every populations row of the series' first observation, so
#'   repeated components are kept and the block's weights are that
#'   observation's weights.
create_series_target <- function(populations) {
  rows <- series_rows(populations)
  # all components of one representative observation per series
  pattern <- rows[
    rows[, .I[obs_c_id == obs_c_id[1L]], by = series]$V1,
    .(series, loc_id, offset, age, dose, weight)
  ]
  ranges <- rows[,
    .(cohort_ref = seq(min(cohort_ref), max(cohort_ref))),
    by = series
  ]
  target <- pattern[ranges, on = .(series), allow.cartesian = TRUE]
  target[, .(
    loc_id,
    cohort = cohort_ref + offset,
    age,
    dose,
    series,
    cohort_ref,
    series_weight = weight
  )]
}

#' Expected value of each series at each cohort
#'
#' @param latent the coverage to combine: either an `imugap_predict` object,
#'   from `predict()` on `target`, or a `data.frame` of known coverage with
#'   columns `loc_id`, `cohort`, `age`, `dose`, and `coverage` (e.g.
#'   `latent_params_sim$coverage`) covering every row of `target`.
#' @param target the target built by `create_series_target()` (and, for
#'   predictions, passed to `predict()`, which keeps only its own target
#'   columns, so the series columns are matched back by row).
#' @param probs length-2 numeric vector; posterior interval to report.
#'
#' @return a `data.table` with one row per `series` and `cohort_ref`, with the
#'   posterior `mean`, `lower`, and `upper` of the weighted coverage across
#'   that block of target rows (all equal for known coverage).
summarise_series <- function(latent, target, probs = c(0.025, 0.975)) {
  target <- as.data.table(target)[, obs_c_id := seq_len(.N)]
  if (inherits(latent, "imugap_predict")) {
    draws <- as.data.table(as.data.frame(latent))[, .(
      obs_c_id,
      draw = iteration + (chain - 1L) * max(iteration),
      coverage
    )]
  } else {
    known <- as.data.table(latent)[, .(
      loc_id = as.character(loc_id),
      cohort = as.integer(cohort),
      age = as.integer(age),
      dose = as.integer(dose),
      coverage
    )]
    draws <- known[target, on = .(loc_id, cohort, age, dose)][, .(
      obs_c_id,
      draw = 1L,
      coverage
    )]
    stopifnot(
      "`latent` must cover every `target` row" = !anyNA(draws$coverage)
    )
  }
  draws <- target[, .(obs_c_id, series, cohort_ref, series_weight)][
    draws,
    on = .(obs_c_id)
  ]
  per_draw <- draws[,
    .(value = sum(series_weight * coverage)),
    by = .(series, cohort_ref, draw)
  ]
  per_draw[,
    .(
      mean = mean(value),
      lower = stats::quantile(value, probs[1L], names = FALSE),
      upper = stats::quantile(value, probs[2L], names = FALSE)
    ),
    by = .(series, cohort_ref)
  ]
}

#' Pair series expected values with the observations
#'
#' @param observations canonical observations (from
#'   `canonicalize_observations()`).
#' @param populations canonical populations matching `observations`.
#' @param expected the output of `summarise_series()`.
#'
#' @return a `data.table` with one row per series and `cohort_ref` in
#'   `expected` (one per observation where several share both), with the
#'   series descriptors from `observation_series()`; a `label` describing the
#'   series' doses and ages; cohort positions `cohort_min`, `cohort_max`, and
#'   `cohort_mid`; the expected `mean`, `lower`, and `upper`; and the
#'   observation's `observed` proportion and `censored` value (`NA` for cohorts
#'   without an observation). Join on `loc_id` to add columns (e.g. a parent
#'   location) for faceting.
compare_series <- function(observations, populations, expected) {
  series <- observation_series(populations)
  info <- unique(series[, !c("obs_c_id", "cohort_ref")])
  info[,
    label := sprintf(
      "Dose %s, %s",
      dose,
      fifelse(
        age_min == age_max,
        paste("Age", age_min),
        paste0("Ages ", age_min, "-", age_max)
      )
    )
  ]
  observed <- series[as.data.table(observations), on = .(obs_c_id)][, .(
    series,
    cohort_ref,
    observed = positive / sample_n,
    censored
  )]
  out <- info[as.data.table(expected), on = .(series)]
  out <- observed[out, on = .(series, cohort_ref)]
  out[, `:=`(
    cohort_min = cohort_ref,
    cohort_max = cohort_ref + span,
    cohort_mid = cohort_ref + mid
  )]
  setcolorder(
    out,
    c("series", "label", "loc_id", "dose", "age_min", "age_max")
  )
  out[]
}

# Populations rows with each observation's cohort offset and series ID.
series_rows <- function(populations) {
  rows <- as.data.table(populations)[, .(
    obs_c_id,
    loc_id = as.character(loc_id),
    cohort = as.integer(cohort),
    age = as.integer(age),
    dose = as.integer(dose),
    weight
  )]
  rows[, cohort_ref := min(cohort), by = obs_c_id]
  rows[, offset := cohort - cohort_ref]
  setorder(rows, obs_c_id, loc_id, offset, age, dose)
  rows[,
    signature := paste(
      loc_id,
      offset,
      age,
      dose,
      signif(weight, 10),
      sep = ":",
      collapse = "|"
    ),
    by = obs_c_id
  ]
  rows[, series := match(signature, unique(signature))]
  rows[, signature := NULL]
  rows[]
}

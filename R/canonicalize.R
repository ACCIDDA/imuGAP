#' @title Canonicalize imuGAP Data Objects
#'
#' @description
#' These functions validate, clean, and convert raw user-supplied data structures
#' (locations, observations, and populations) into the canonical forms required
#' by the `[sampling()]` sampler and the underlying Stan models.
#'
#' @details
#' The `imuGAP` hierarchical modeling framework requires data structures to adhere to
#' specific relational and format constraints. The three canonicalize functions
#' process and validate these inputs as described below:
#'
#' ## Locations (`canonicalize_locations`)
#' The `[sampling()]` sampler supports hierarchical models of arbitrary depth
#' (e.g., 1-layer root only, 2-layer root + sub-locations, 3-layer like
#' state -> county -> school, or deeper regional partitions). This method checks
#' location structure validity and returns a canonical version including layer
#' membership.
#'
#' A valid structure has:
#' - a unique root,
#' - no cycles,
#' - no duplicate `loc_id`s, and
#' - **branching constraints**: every location node must have either **0 offspring**
#'   (leaf location) or **at least 2 offspring** (>= 2 children). Single-child
#'   chains (a parent location with exactly 1 child) are rejected to ensure
#'   variance components are statistically identifiable across adjacent layers.
#'
#' Users may explicitly identify the root `loc_id` by providing a row with
#' `parent_id` equal to `NA`. Otherwise, any `parent_id` that does not appear
#' in `loc_id` is treated as the root.
#'
#' If the input is valid, this method will create the canonicalized version.
#' In that version, all ids run from 1:N, where N is the number of distinct
#' ids. That order is determined by layer order, then position of parent
#' within its layer, then "natural" order (i.e., whatever base R `sort()`
#' yields).
#'
#' If the optional `population` column is provided, child location populations
#' must sum to their parent location's population at every hierarchy layer. A
#' parent with an `NA` population will automatically take on the sum of all
#' child locations. If the column is not provided, outermost leaves will be
#' will all be assigned an equal size, and then accumulated up to parent entities.
#' This assumption treats the outermost entities as equally contributing, though
#' intermediate entities will be weighted by their number of offspring.
#'
#' ## Observations (`canonicalize_observations`)
#' The observations object documents observations used to fit the
#' model. Conceptually, each row represents an observation of vaccination status
#' within a population. That population need not be uniform
#' (see `[canonicalize_populations()]`) or concerning a single cohort or time:
#' each observation should generally be the best available resolution data. That
#' resolution can vary across rows. The sampler uses information
#' about the resolutions to automatically figure out how to compare the latent
#' process model to those different observations.
#'
#' ## Censoring (the optional `censored` column)
#' An observation can be exact, or it can bound the true coverage from one
#' side. The value of `censored` is the end of the unit interval that the true
#' coverage lies toward, relative to the observed coverage `positive / sample_n`:
#'
#'  - `NA`: uncensored. The observed count is taken at face value and
#'    contributes `P(Y = positive)` to the likelihood.
#'  - `0`: left-censored. The true coverage lies between **0** and the observed
#'    coverage, i.e. the observation is an *upper bound*. Use this for sources
#'    suspected of over-reporting, e.g. administrative records that miss
#'    unvaccinated children. Contributes `P(Y <= positive)`.
#'  - `1`: right-censored. The true coverage lies between the observed coverage
#'    and **1**, i.e. the observation is a *lower bound*. Use this when the
#'    indicator counts children with *all* of a set of vaccines (including the
#'    target): full-set coverage is the minimum coverage for the target.
#'    Contributes `P(Y >= positive)`.
#'
#' Here `Y ~ Binomial(sample_n, p)`, with `p` the modeled coverage. Two edge
#' cases carry no information and could be dropped: a left-censored observation
#' with `positive == sample_n` (an upper bound of 100%), and a right-censored
#' observation with `positive == 0` (a lower bound of 0%).
#'
#' When at least some of the data are censored, you must supply the `censored`
#' column to correctly estimate coverage; otherwise all observations are
#' treated as uncensored.
#'
#' ## Populations (`canonicalize_populations`)
#' This method validates the meta-data associated with the observations, as well
#' as converting that meta-data to use the canonical id formats.
#'
#' Weights must be non-negative, finite numbers with no `NA` values. If not
#' explicitly supplied, weights default to 1 for observations with a single
#' contributing row.
#'
#' Regarding "cohorts" and "ages": these are counted from 1, in *time steps*. A time
#' step is whatever resolution suits your data (e.g. weeks, months, quarters, or
#' years); `imuGAP` does not assume any particular one. As long as you use it
#' consistently, including in the `dose_schedule` of `[imugap_options()]`, estimation
#' takes on the meaning of your unit. Examples in this package use yearly steps.
#'
#' A *point* population is a single location, age, cohort, and dose. Each row of
#' `populations`, and of a prediction target, describes one point population.
#'
#' @param locations a `[data.frame()]` with columns `loc_id` and `parent_id`
#'   of matching types, and optionally a `population` column of numeric counts.
#'   See Details for restrictions.
#' @param observations a `[data.frame()]` containing observed data, with at least
#'   three columns:
#'   - an `obs_id` column; any type, as long as unique, non-NA
#'   - a `positive` column; non-negative integers, the observed number of
#'     vaccinated individuals
#'   - a `sample_n` column; positive integers, the number of individuals
#'     sampled, must be greater than or equal to `positive`
#'   - optionally, a `censored` column; numeric, `NA` (uncensored), 0
#'     (left-censored: true coverage between 0 and observed), or 1
#'     (right-censored: true coverage between observed and 1); if not present,
#'     will be assumed `NA`. See Details.
#' @param populations a `[data.frame()]` containing observation metadata, one row per
#'   point population, with columns:
#'  - `obs_id`, any type; the observation the row concerns (i.e. id shared with
#'    an observations data object)
#'  - `loc_id`, any type; the location the row concerns (i.e. id shared with a
#'    locations data object)
#'  - `dose`, a non-zero, positive integer (1, 2, ...); what dose row concerns
#'  - `cohort`, a positive integer; the cohort at the location row concerns
#'  - `age`, a positive integer; the age of that cohort row concerns
#'  - `weight`, a numeric, (0, 1); the relative contribution of this row to an
#'    observation. Optional if each population row has a unique `obs_id`.
#' @param drop_extra logical scalar; drop extraneous columns? (default: `TRUE`).
#' @param max_cohort optional integer scalar; maximum birth cohort permitted.
#' @param max_age optional integer scalar; maximum age permitted.
#' @param max_dose optional integer scalar; maximum dose number permitted.
#' @param imugap_opts optional named list of `imuGAP` model options, created by
#'   [imugap_options()].
#'
#' @name canonicalize
#' @aliases canonicalize_locations canonicalize_observations canonicalize_populations
#' @importFrom data.table setkey data.table setattr
#' @global .
#' @autoglobal
NULL

#' @title Mark object as canonicalized
#'
#' @description
#' Attaches internal attribute marking the object as canonical for a target class.
#'
#' @param x a `[data.table()]` to mark.
#' @param target_class string class name ('locations', 'observations', 'populations').
#'
#' @return a `[data.table()]`, the modified table with attribute attached.
#'
#' @importFrom data.table setattr
#' @keywords internal
#' @noRd
mark_canonical <- function(x, target_class) {
  setattr(x, "imuGAP-canonical", target_class)
  x[]
}

#' @title Check if an object is canonical
#'
#' @description
#' Verifies whether `dt` has been canonicalized for `target_class`.
#'
#' @param dt a `[data.table()]` (or compatible object).
#' @param target_class a string, one of 'locations', 'observations', 'populations'.
#'
#' @return a logical scalar, `TRUE` if `dt` is canonical for `target_class`, `FALSE` otherwise.
#'
#' @keywords internal
#' @noRd
is_canonical <- function(dt, target_class) {
  canonical <- attr(dt, "imuGAP-canonical", exact = TRUE)
  !is.null(canonical) && (canonical == target_class)
}

#' @rdname canonicalize
#' @return for `canonicalize_locations()`: a `[data.table()]`, with:
#'  - `loc_id`, `parent_id` columns as originally supplied, possibly reordered
#'  - `loc_c_id`, `loc_cp_id` columns, canonicalized id/parent_id columns,
#'    representing the order that will be used in the sampler
#'  - `layer` column, an integer from 1 (root), 2 (root children),
#'    3 (grandchildren), &c
#'  - `layer_bound` column, an integer starting from 1 by layer. This provides
#'    index slice information used in the stan model.
#'  - `population` column, positive numeric population totals, preserved and
#'    validated for hierarchical sum consistency across parent-child nodes
#'    (with missing parent populations automatically imputed from child sums).
#'    If not supplied in input `locations`, leaf entities (those with no offspring)
#'    default to 1.0 and parent populations are imputed from child sums.
#'
#' @examples
#' # --- canonicalize_locations ---
#' data("locations_sim")
#' locations_sim
#' canonicalize_locations(locations_sim)
#' # can also be provided in non-canonical order, and with an implicit root
#' weird_locations <- subset(locations_sim, !is.na(parent_id))[
#'   sample(nrow(locations_sim) - 1L)
#' ]
#' canonicalize_locations(weird_locations)
#' @autoglobal
#' @export
canonicalize_locations <- function(locations) {
  # if already canonical, return
  if (is_canonical(locations, "locations")) {
    return(locations[])
  }

  locations <- data.table::as.data.table(locations)

  # Check that locations has required structure
  assert_cols(
    locations,
    c("loc_id", "parent_id"),
    warn_extra = TRUE,
    allowed_extra = "population"
  )

  # check for missing ids
  stop_fmt_if(
    locations[, any(is.na(loc_id))],
    ERR_LOCATIONS_NA_ID,
    n_nas = locations[is.na(loc_id), .N],
    rows = locations[, which(is.na(loc_id))]
  )

  # check for duplicate ids
  dupes <- locations[duplicated(loc_id), unique(loc_id)]
  stop_fmt_if(
    length(dupes) > 0,
    ERR_LOCATIONS_UNIQUE_IDS,
    n_duplicates = length(dupes),
    duplicates = dupes
  )

  # Find candidate unique root
  potential_root <- locations[is.na(parent_id), loc_id] |> unique()
  if (!length(potential_root)) {
    # if no explicit root, find implicit root
    potential_root <- setdiff(locations$parent_id, locations$loc_id) |> unique()
  }
  len_p_root <- length(potential_root)

  # Error if not exactly one root
  stop_fmt_if(
    len_p_root != 1L,
    ERR_LOCATIONS_SINGLE_ROOT,
    n_roots = len_p_root,
    details = if (len_p_root) {
      format_message(
        ERR_LOCATIONS_ROOT_DETAILS,
        roots = potential_root
      )
    } else {
      ""
    }
  )

  # if root is implicit, add it to the data
  if (!locations[loc_id == potential_root, .N]) {
    locations <- rbind(
      data.table(loc_id = potential_root),
      locations,
      fill = TRUE
    )
  }

  # recursively assign layer membership, starting with root
  on_layer <- 1L
  locations$layer <- NA_integer_
  locations[is.na(parent_id), layer := on_layer]
  layer_members <- locations[layer == on_layer, loc_id]

  while (locations[, any(is.na(layer))]) {
    on_layer <- on_layer + 1L
    locations[parent_id %in% layer_members, layer := on_layer]
    layer_members <- locations[layer == on_layer, loc_id]
    # check for cycles - if we have not assigned any new layer members,
    # but still have unassigned locations, then we have a cycle
    stop_fmt_if(
      length(layer_members) == 0L && locations[, any(is.na(layer))],
      ERR_LOCATIONS_NO_CYCLES,
      n_locations = locations[is.na(layer), .N],
      locations = locations[is.na(layer), loc_id]
    )
  }

  # check that each location has either 0 or strictly greater than 1 offspring
  child_counts <- locations[!is.na(parent_id), .N, by = parent_id]
  single_child_parents <- child_counts[N == 1L, parent_id]
  stop_fmt_if(
    length(single_child_parents) > 0L,
    ERR_LOCATIONS_OFFSPRING_COUNT,
    n_locations = length(single_child_parents),
    locations = paste0("'", single_child_parents, "'")
  )

  # Validate population hierarchy if population column is present
  locations <- validate_location_populations(locations)

  # canonicalize ids, by layer, then parent position, then natural order

  setkey(locations, layer, parent_id, loc_id)
  locations[, loc_c_id := seq_len(.N)]
  locations[
    locations[, .(parent_id = loc_id, loc_cp_id = loc_c_id)],
    on = .(parent_id),
    loc_cp_id := loc_cp_id
  ]

  locations[, layer_bound := seq_len(.N), by = layer]
  locations[, layer_bound := min(layer_bound), by = loc_cp_id]

  mark_canonical(locations, "locations")
}

#' @title Impute and validate location population hierarchy
#'
#' @description
#' Imputes missing parent populations from child location sums and validates
#' that child location populations sum to their parent location's population at
#' every layer of the hierarchy.
#'
#' @param locations a `[data.table()]` with columns `loc_id`, `parent_id`, `layer`,
#'   and optionally `population`.
#'
#' @return a `[data.table()]`, `locations` with missing parent populations imputed
#'   and hierarchy consistency validated.
#'
#' @autoglobal
#' @keywords internal
#' @noRd
validate_location_populations <- function(locations) {
  # Identify parents vs leaves
  parent_ids <- locations[!is.na(parent_id), unique(parent_id)]
  leaf_ids <- setdiff(locations$loc_id, parent_ids)

  if (!"population" %in% names(locations)) {
    locations[, population := NA_real_]
    locations[loc_id %in% leaf_ids, population := 1.0]
  } else {
    stop_fmt_if(
      !is.numeric(locations$population),
      ERR_LOCATIONS_POP_NUMERIC,
      class = class(locations$population)[1L]
    )

    locations[, population := as.numeric(population)]

    # Check that existing non-NA populations are positive and finite
    invalid_pop <- locations[
      !is.na(population) & (population <= 0 | !is.finite(population)),
      .N
    ]
    stop_fmt_if(
      invalid_pop > 0L,
      ERR_LOCATIONS_POP_POSITIVE,
      n_invalid = invalid_pop
    )

    # Leaves cannot have NA population
    na_leaves <- locations[loc_id %in% leaf_ids & is.na(population), loc_id]
    stop_fmt_if(
      length(na_leaves) > 0L,
      ERR_LOCATIONS_POP_LEAF_NA,
      n_locations = length(na_leaves),
      locations = paste0("'", na_leaves, "'", collapse = ", ")
    )
  }

  # Bottom-up recursion across layers: from max_layer down to 1
  max_layer <- max(locations$layer, na.rm = TRUE)
  if (max_layer >= 2L) {
    for (lyr in seq(max_layer, 1L, by = -1L)) {
      parents_at_layer <- locations[
        layer == lyr & loc_id %in% parent_ids,
        unique(loc_id)
      ]
      for (pid in parents_at_layer) {
        child_sum <- locations[parent_id == pid, sum(population)]
        parent_pop <- locations[loc_id == pid, population]
        if (is.na(parent_pop)) {
          locations[loc_id == pid, population := child_sum]
        } else {
          stop_fmt_if(
            abs(child_sum - parent_pop) > 1e-6,
            ERR_LOCATIONS_POP_SUM_MISMATCH,
            pid = pid,
            child_sum = child_sum,
            parent_pop = parent_pop
          )
        }
      }
    }
  }

  locations
}

#' @rdname canonicalize
#' @return for `canonicalize_observations()`: a `[data.table()]`, canonical observation object with:
#'  - an `obs_c_id` column, an integer sequence from 1; the order observations
#'    will be passed to estimation
#'  - the original `obs_id` column, possibly reordered
#'  - `positive` and `sample_n` columns, possibly reordered
#'  - a `censored` column; all `NA`, if not present in original `observations`
#'    argument
#'
#' @examples
#' # --- canonicalize_observations ---
#' data("observations_sim")
#' observations_sim
#' canonicalize_observations(observations_sim)
#' @autoglobal
#' @export
canonicalize_observations <- function(observations, drop_extra = TRUE) {
  # if already canonical, return
  if (is_canonical(observations, "observations")) {
    return(observations[])
  }

  observations <- data.table::as.data.table(observations)
  assert_cols(observations, c("obs_id", "positive", "sample_n"))

  # check id column validity
  stop_fmt_if(
    observations[, any(is.na(obs_id))],
    ERR_OBS_NA_ID,
    n_nas = observations[is.na(obs_id), .N],
    rows = observations[, which(is.na(obs_id))]
  )

  dupes <- observations[, which(duplicated(obs_id))]
  stop_fmt_if(
    length(dupes) > 0,
    ERR_OBS_DUP_ID,
    n_duplicates = length(dupes),
    duplicates = dupes
  )

  # check scientific data validity
  assert_nonneg_integer(observations, "positive")
  assert_positive_integer(observations, "sample_n")

  stop_fmt_if(
    observations[, any(positive > sample_n)],
    ERR_OBS_POS_GT_SAMPLE,
    n_rows = observations[positive > sample_n, .N],
    obs_ids = observations[positive > sample_n, obs_id],
    rows = observations[, which(positive > sample_n)]
  )

  if ("censored" %in% names(observations)) {
    # an all-NA column (e.g. empty in a CSV) reads as logical; NA is the
    # documented "uncensored" value, so treat it as none censored
    if (observations[, is.logical(censored) && all(is.na(censored))]) {
      # full-length RHS: `:=` would coerce a scalar NA_real_ back to logical
      observations[, censored := as.numeric(censored)]
    }
    # confirmed censored is numeric, and only contains NA, 0, or 1
    stop_fmt_if(!is.numeric(observations$censored), ERR_OBS_CENSORED_NUMERIC)
    stop_fmt_if(
      observations[, any(!is.na(censored) & !(censored %in% c(0, 1)))],
      ERR_OBS_CENSORED_VALUES,
      rows = observations[, which(!is.na(censored) & !(censored %in% c(0, 1)))]
    )
  } else {
    observations[, censored := NA_real_]
  }

  # Drop uninformative censored endpoints: P(Y <= n) = 1 (left-censored with
  # positive == sample_n) or P(Y >= 0) = 1 (right-censored with positive == 0).
  is_left_full <- !is.na(observations$censored) &
    observations$censored == 0 &
    observations$positive == observations$sample_n
  is_right_zero <- !is.na(observations$censored) &
    observations$censored == 1 &
    observations$positive == 0L
  uninf_mask <- is_left_full | is_right_zero
  if (any(uninf_mask)) {
    warn_fmt_if(
      TRUE,
      MSG_OBS_UNINFORMATIVE_DROPPED,
      n_dropped = sum(uninf_mask),
      obs_ids = paste(observations[uninf_mask, obs_id], collapse = ", "),
      rows = which(uninf_mask)
    )
    observations <- observations[!uninf_mask]
  }

  # canonicalize ids: order by censoring, then original obs_id.
  # this results in uncensored, then left-censored, then right-censored
  # observations.
  setkey(observations, censored, obs_id)
  observations[, obs_c_id := seq_len(.N)]

  if (drop_extra) {
    observations <- observations[, .(
      obs_c_id,
      positive,
      sample_n,
      censored,
      obs_id
    )]
  }

  mark_canonical(observations, "observations")
}

#' @title Validate consistency between dose schedule and population metadata
#'
#' @description
#' Validates that population metadata doses and ages are consistent with the
#' configured dose schedule changepoints.
#'
#' @param dose_schedule integer vector of dose eligibility changepoints.
#' @param wts `[data.table()]` containing population metadata with `dose`, `age`, and `obs_id`.
#'
#' @return invisibly returns `TRUE` on success.
#'
#' @keywords internal
#' @noRd
validate_dose_schedule <- function(dose_schedule, wts) {
  n_doses <- length(dose_schedule)

  stop_fmt_if(
    any(wts$dose > n_doses),
    ERR_POP_DOSE_EXCEEDS_SCHED,
    n_doses = n_doses,
    max_dose = max(wts$dose)
  )

  # Final dose must be observed in populations
  stop_fmt_if(
    !any(wts$dose == n_doses),
    ERR_DOSE_FINAL_NOT_OBSERVED,
    n_doses = n_doses
  )

  # Check that every observation has at least one age strictly greater than dose changepoint
  obs_summary <- wts[, .(dose = dose[1L], max_obs_age = max(age)), by = obs_id]
  for (k in seq_len(n_doses)) {
    k_obs <- obs_summary[dose == k]
    if (nrow(k_obs) > 0L) {
      invalid_obs <- k_obs[get("max_obs_age") <= dose_schedule[k], obs_id]
      stop_fmt_if(
        length(invalid_obs) > 0L,
        ERR_POP_DOSE_INCOMPATIBLE,
        dose = k,
        sched_age = dose_schedule[k]
      )
    }
  }
  invisible(TRUE)
}

#' @rdname canonicalize
#' @return for `canonicalize_populations()`: a `[data.table()]`, canonical populations object
#'  mirroring the input `populations` with:
#'  - `obs_c_id`, the observation id the row concerns, canonicalized to match
#'    the canonical observation ids
#'  - `loc_c_id`, the location id the row concerns, canonicalized to match
#'  - reordered to `obs_c_id` order
#'
#' @examples
#' # --- canonicalize_populations ---
#' data("populations_sim"); data("locations_sim"); data("observations_sim")
#' populations_sim
#' canonicalize_populations(populations_sim, observations_sim, locations_sim)
#' @autoglobal
#' @export
canonicalize_populations <- function(
  populations,
  observations,
  locations,
  max_cohort,
  max_age,
  max_dose,
  imugap_opts
) {
  if (is_canonical(populations, "populations")) {
    if (!missing(imugap_opts)) {
      stop_fmt_if(
        !inherits(imugap_opts, "imugap_options"),
        ERR_IMUGAP_OPTS_CLASS
      )
      warn_fmt_if(
        !missing(max_dose),
        MSG_POP_OPTS_OVERRIDE_MAX_DOSE,
        max_dose = max_dose
      )
      validate_dose_schedule(imugap_opts$dose_schedule, populations)
    }
    return(populations[])
  }

  # using internal methods, check that populations has the correct structure
  populations <- data.table::as.data.table(populations)

  assert_cols(
    populations,
    c("obs_id", "loc_id", "cohort", "age", "dose")
  )

  if (!"weight" %in% names(populations)) {
    stop_fmt_if(any(duplicated(populations$obs_id)), ERR_POP_MISSING_WEIGHT_COL)
    populations[, weight := 1.0]
  }

  observations <- canonicalize_observations(observations)
  locations <- canonicalize_locations(locations)

  orphan_mask <- !populations$obs_id %in% observations$obs_id
  if (any(orphan_mask)) {
    orphan_ids <- unique(populations$obs_id[orphan_mask])
    warn_fmt_if(
      TRUE,
      MSG_POP_ORPHANED_DROPPED,
      n_dropped = sum(orphan_mask),
      obs_ids = paste(orphan_ids, collapse = ", "),
      rows = which(orphan_mask)
    )
    populations <- populations[!orphan_mask]
  }

  if (!missing(imugap_opts)) {
    stop_fmt_if(!inherits(imugap_opts, "imugap_options"), ERR_IMUGAP_OPTS_CLASS)
    warn_fmt_if(
      !missing(max_dose),
      MSG_POP_OPTS_OVERRIDE_MAX_DOSE,
      max_dose = max_dose
    )
    assert_positive_integer(populations, "dose")
    validate_dose_schedule(imugap_opts$dose_schedule, populations)
  } else {
    assert_maxed_pos_integer(populations, "dose", max_dose)
  }

  # check that populations id correspond to all observation ids
  assert_set_equivalence(populations, "obs_id", observations$obs_id)

  # check that populations locations are all *within* locations ids;
  assert_subset(populations, "loc_id", locations$loc_id)

  # check that maximum layer depth has at least some associated observations
  max_layer <- max(locations$layer)
  max_layer_locs <- locations[layer == max_layer, loc_id]
  stop_fmt_if(
    !any(populations$loc_id %in% max_layer_locs),
    ERR_POP_MAX_LAYER_OBS,
    max_depth = max_layer
  )

  # check cohort and age if max values provided
  assert_maxed_pos_integer(populations, "cohort", max_cohort)
  assert_maxed_pos_integer(populations, "age", max_age)

  # check that weights are positive and sum to 1 by obs_id
  assert_unit_weights(populations, "obs_id")

  # introduce canonical id
  populations[observations, on = .(obs_id), obs_c_id := obs_c_id]
  populations[locations, on = .(loc_id), loc_c_id := loc_c_id]

  setkey(populations, obs_c_id, loc_c_id, cohort, age, dose)

  populations[, range_start := seq_len(.N)]
  populations[, range_start := min(range_start), by = obs_c_id]

  mark_canonical(populations, "populations")
}

#' @title Canonicalize a target against a fit
#'
#' @description
#' Normalizes a prediction target and validates it against a specific `imugap_fit`.
#'
#' @details
#' Accepts either the output of `[create_target()]` or a plain `data.frame` / `data.table`
#' with `loc_id`, `age`, `cohort`, and `dose` columns (optionally `weight`, `obs_id`, and
#' `obs_c_id`). Each row is a *point* population (a single location, age, cohort, and dose),
#' and rows sharing an observation (`obs_id` or `obs_c_id`) are combined into one predicted
#' coverage, weighted by `weight`; without either column, each row is its own observation.
#' Without a `weight` column, the rows of each observation are weighted uniformly (so a
#' single row has weight 1), with a message when any observation has several rows; a
#' supplied `weight` column is not rescaled. The rows of an observation must:
#'
#' - have weights in (0, 1] that sum to 1;
#' - share one `loc_id` and one `dose`;
#' - cover distinct, contiguous ages; and
#' - be a snapshot in time, i.e. `cohort + age` is constant.
#'
#' These let `[predict.imugap_fit()]` report each observation as an age group at one
#' location, cohort, and dose. The function also fills `obs_c_id` (numbering the
#' observations from 1 in order of first appearance of `obs_id`) and `weight` when
#' absent (a supplied `obs_c_id` may number the observations in any order, but must match
#' `obs_id` one-to-one when both are present), sorts rows by `obs_c_id`, checks that every
#' `loc_id` exists in the fit and that `dose`, `age`, and `cohort` are within the fit's ranges,
#' and adds the
#' canonical `loc_c_id`. Errors on any invalid value. `[predict.imugap_fit()]` calls
#' this internally, so most users do not call it directly.
#'
#' @param target a target: the output of `[create_target()]`, or a
#'   `[data.frame()]` with `loc_id`, `age`, `cohort`, and `dose` columns.
#' @param fit an object of class `imugap_fit` returned by `[sampling()]`.
#'
#' @return a `[data.table()]`, validated target with columns `obs_c_id`, `loc_id`,
#'   `age`, `cohort`, `dose`, and `weight` (and `obs_id`, when supplied), one row per
#'   point population, plus the canonical `loc_c_id` added.
#'
#' @seealso `[create_target()]`, `[predict.imugap_fit()]`
#'
#' @examples
#' data("fit_sim")
#' target <- create_target(
#'   location = c("Blue Heron School", "Bluebird Learning Center"),
#'   age_min = c(1, 2, 3), cohort = 5, dose = c(1), mode = "snapshot"
#' )
#' canonicalize_target(target, fit_sim)
#'
#' @importFrom data.table as.data.table between
#' @autoglobal
#' @export
canonicalize_target <- function(target, fit) {
  target <- assert_dt_able(target, copy = TRUE) # the input is not modified
  assert_cols(target, c("loc_id", "age", "cohort", "dose"))
  # whole numbers here; their ranges are checked against the fit below
  assert_as_integer(target, "dose", name = "target")
  assert_as_integer(target, "age", name = "target")
  assert_as_integer(target, "cohort", name = "target")

  # observation ids: `obs_id` labels the observations and `obs_c_id` numbers them
  # from 1; with neither, each row is its own observation
  if ("obs_id" %in% names(target)) {
    stop_fmt_if(anyNA(target$obs_id), ERR_TARGET_INVALID_OBS_ID, n = 0L)
    if (!"obs_c_id" %in% names(target)) {
      target[, obs_c_id := match(obs_id, unique(obs_id))]
    } else {
      # any numbering will do, so long as the two columns correspond one-to-one
      n_pairs <- data.table::uniqueN(target, by = c("obs_id", "obs_c_id"))
      stop_fmt_if(
        n_pairs != data.table::uniqueN(target$obs_id) ||
          n_pairs != data.table::uniqueN(target$obs_c_id),
        ERR_TARGET_INVALID_OBS_C_ID,
        n = 0L
      )
    }
  }
  if ("obs_c_id" %in% names(target)) {
    assert_positive_integer(target, "obs_c_id")
    assert_set_equivalence(
      target,
      "obs_c_id",
      seq_len(data.table::uniqueN(target$obs_c_id))
    )
  } else {
    target[, obs_c_id := seq_len(.N)]
  }
  data.table::setorderv(target, "obs_c_id")

  # weight: default to uniform within each observation; supplied weights are checked
  # as they are
  if (!"weight" %in% names(target)) {
    target[, weight := 1 / .N, by = obs_c_id]
    n_multi <- sum(tabulate(target$obs_c_id) > 1L)
    inform_fmt_if(n_multi > 0L, MSG_TARGET_UNIFORM_WEIGHTS, n_obs = n_multi)
  }
  assert_unit_weights(target, "obs_c_id")

  # observations of several rows must be representable as an age group at one
  # location, cohort, and dose: a snapshot in time over contiguous ages
  n_rows <- target[, .N, by = obs_c_id]
  if (any(n_rows$N > 1L)) {
    multi <- target[
      obs_c_id %in% n_rows[N > 1L, obs_c_id],
      list(
        n_rows = .N,
        n_loc = data.table::uniqueN(loc_id),
        n_dose = data.table::uniqueN(dose),
        n_age = data.table::uniqueN(age),
        age_span = max(age) - min(age) + 1,
        n_snapshot = data.table::uniqueN(cohort + age)
      ),
      by = obs_c_id
    ]
    bad_loc_dose <- multi[n_loc > 1L | n_dose > 1L, obs_c_id]
    stop_fmt_if(
      length(bad_loc_dose) > 0L,
      ERR_TARGET_OBS_LOC_DOSE,
      obs_c_id = bad_loc_dose,
      n = 0L
    )
    bad_ages <- multi[n_age != n_rows | age_span != n_rows, obs_c_id]
    stop_fmt_if(
      length(bad_ages) > 0L,
      ERR_TARGET_OBS_AGES,
      obs_c_id = bad_ages,
      n = 0L
    )
    bad_cohorts <- multi[n_snapshot > 1L, obs_c_id]
    stop_fmt_if(
      length(bad_cohorts) > 0L,
      ERR_TARGET_OBS_COHORTS,
      obs_c_id = bad_cohorts,
      n = 0L
    )
  }

  # --- validate against the fit ---
  invalid_locs <- setdiff(target$loc_id, fit$locations$loc_id)
  stop_fmt_if(
    length(invalid_locs) > 0,
    ERR_TARGET_INVALID_LOCS,
    invalid_locs = invalid_locs,
    n = 0L
  )

  invalid_dose_rows <- target[, which(!between(dose, 1L, fit$data$n_doses))]
  stop_fmt_if(
    length(invalid_dose_rows) > 0,
    ERR_TARGET_INVALID_DOSE,
    n_doses = fit$data$n_doses,
    rows = invalid_dose_rows,
    n = 0L
  )

  invalid_age_rows <- target[, which(!between(age, 1L, fit$data$n_yr))]
  stop_fmt_if(
    length(invalid_age_rows) > 0,
    ERR_TARGET_INVALID_AGE,
    n_yr = fit$data$n_yr,
    rows = invalid_age_rows,
    n = 0L
  )

  invalid_cohort_rows <- target[, which(
    !between(cohort, 1L, fit$data$n_cohort)
  )]
  stop_fmt_if(
    length(invalid_cohort_rows) > 0,
    ERR_TARGET_INVALID_COHORT,
    n_cohort = fit$data$n_cohort,
    rows = invalid_cohort_rows,
    n = 0L
  )

  # keep the canonical columns in order, then add loc_c_id from the fit.
  cols <- c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight")
  if ("obs_id" %in% names(target)) {
    cols <- c(cols, "obs_id")
  }
  target <- target[, .SD, .SDcols = cols]
  target[fit$locations, on = .(loc_id), loc_c_id := loc_c_id]
  mark_canonical(target, "target")
}

#' @title Summarize a canonical target as observations
#'
#' @description
#' Collapses the point populations of a canonical target into one row per
#' observation: the age group the observation covers, at one location, cohort, and
#' dose. This is the observation-level view of a target that `[predict.imugap_fit()]`
#' reports predictions for.
#'
#' @param target a canonical target, from `[canonicalize_target()]`, whose
#'   observations each have a single location and dose and cover contiguous ages in a
#'   snapshot in time.
#'
#' @return a `[data.table()]` with one row per observation, in `obs_c_id` order, and
#'   columns `obs_c_id`, `obs_id` (if in `target`), `loc_id`, `age_min`, `age_max`
#'   (the oldest age plus 1, so `[age_min, age_max)` as for observations), `cohort`
#'   (that of the oldest age), and `dose`.
#'
#' @keywords internal
#' @noRd
#' @autoglobal
target_observations <- function(target) {
  oldest <- target[order(obs_c_id, -age)][!duplicated(obs_c_id)]
  ages <- target[, list(age_min = min(age), age_max = max(age)), by = obs_c_id]
  ages[, age_max := age_max + 1L]
  obs <- oldest[ages[, list(obs_c_id, age_min, age_max)], on = "obs_c_id"]
  cols <- c(
    "obs_c_id",
    intersect("obs_id", names(obs)),
    "loc_id",
    "age_min",
    "age_max",
    "cohort",
    "dose"
  )
  obs[, .SD, .SDcols = cols]
}

#' @title Canonicalize and validate Stan options
#'
#' @description
#' Validates that `stan_opts` is an options object constructed by [stan_options()]
#' (or [flexstanr::stan_options()]), guarantees required field invariants such as
#' `threads_per_chain`, and tags a checkable class for type compliance until flexstanr
#' provides native S3 classes.
#'
#' @param stan_opts a list or object representing sampler configuration.
#'
#' @return a validated `stan_opts` object with class `"flexstan_options"`, guaranteed
#'   integer scalar `threads_per_chain`, and validated `backend`.
#'
#' @keywords internal
#' @noRd
canonicalize_stan_options <- function(stan_opts) {
  is_compliant <- inherits(stan_opts, "flexstan_options") ||
    inherits(stan_opts, "flexstanr_options") ||
    inherits(stan_opts, "stan_options") ||
    (is.list(stan_opts) && !is.null(stan_opts$backend))

  stop_fmt_if(!is_compliant, ERR_STAN_OPTS_CLASS)

  # Guarantee invariant: threads_per_chain is always present as integer scalar
  if (is.null(stan_opts$threads_per_chain)) {
    stan_opts$threads_per_chain <- 1L
  } else {
    stan_opts$threads_per_chain <- as.integer(stan_opts$threads_per_chain)
  }

  if (!inherits(stan_opts, "flexstan_options")) {
    class(stan_opts) <- c("flexstan_options", class(stan_opts))
  }

  stan_opts
}

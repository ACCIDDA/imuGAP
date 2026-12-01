# ==============================================================================
# Centralized Error and Warning Messages, Formatting, and Signaling Infrastructure
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Message Formatting and Signaling Functions
# ------------------------------------------------------------------------------

#' @title Format a message string with named placeholders or sprintf specifiers
#'
#' @description
#' Formats a template string. If named arguments are provided and `{name}`
#' placeholders exist in `fmt`, `{name}` tokens are replaced with matching argument values.
#' Otherwise, arguments are forwarded to [sprintf()].
#'
#' @param fmt character template string.
#' @param ... values to interpolate.
#' @param width integer maximum width for vector formatting via `toString()` (default: `80L`).
#'
#' @return a character scalar, the formatted message.
#'
#' @keywords internal
#' @noRd
format_message <- function(fmt, ..., width = 80L) {
  args <- list(...)
  if (length(args) == 0L) {
    return(fmt)
  }
  arg_names <- names(args)
  if (!is.null(arg_names) && any(nzchar(arg_names))) {
    for (i in seq_along(args)) {
      nm <- arg_names[i]
      if (nzchar(nm)) {
        fmt <- gsub(
          paste0("{", nm, "}"),
          toString(args[[i]], width = width),
          fmt,
          fixed = TRUE
        )
      }
    }
    fmt
  } else {
    sprintf(fmt, ...)
  }
}

#' @title Construct an imuGAP validation condition
#'
#' @description
#' Builds an error or warning condition carrying structured data alongside its
#' message, so callers can read fields instead of parsing message text.
#'
#' @param type character scalar; 'error', 'warning', or 'message'.
#' @param message character scalar; the formatted condition message.
#' @param id character scalar; the name of the message template (e.g.
#'   `"ERR_OBS_NA_ID"`), or `NA` if unknown.
#' @param fields a named list of additional fields to attach (default: `list()`).
#' @param call the call to attribute the condition to (default: `NULL`).
#'
#' @return a condition of class `imugap_error`, `imugap_warning`, or
#'   `imugap_message`, also inheriting from `error`, `warning`, or `message`, with
#'   elements `message`, `call`,
#'   `id`, and `fields`. Non-reserved fields are also available directly on the
#'   condition. Names `message`, `call`, `id`, and `fields` are reserved and
#'   available only through `fields`.
#'
#' @keywords internal
#' @noRd
imugap_condition <- function(type, message, id, fields = list(), call = NULL) {
  type <- match.arg(type, c("error", "warning", "message"))
  reserved <- c("message", "call", "id", "fields")
  direct_fields <- fields[!names(fields) %in% reserved]
  structure(
    c(
      list(message = message, call = call, id = id, fields = fields),
      direct_fields
    ),
    class = c(paste0("imugap_", type), type, "condition")
  )
}

#' @title Signal an error if a condition is met with formatted message
#'
#' @description
#' Evaluates `cond` and if `TRUE`, raises an `imugap_error` formatted with
#' `format_message()`. The error's `id` is the name of the template passed as
#' `fmt`, and each named argument in `...` is attached as a field with its raw
#' value, whether or not the template prints it. All values are available in
#' the error's `fields` list; non-reserved names are also available directly.
#'
#' @param cond logical expression to evaluate.
#' @param fmt character format string, passed as a template constant (e.g.
#'   `ERR_OBS_NA_ID`) so its name can be recorded as the error `id`.
#' @param ... additional arguments passed to `format_message()`.
#' @param n frame offset integer specifying call stack depth for call attribution
#'   (default: `1L`). If `n <= 0L`, call attribution is suppressed (`NULL`).
#'
#' @keywords internal
#' @noRd
stop_fmt_if <- function(cond, fmt, ..., n = 1L) {
  if (isTRUE(cond)) {
    call_obj <- if (n > 0L) sys.call(-n) else NULL
    fmt_expr <- substitute(fmt)
    id <- if (is.name(fmt_expr)) as.character(fmt_expr) else NA_character_
    args <- list(...)
    fields <- if (is.null(names(args))) list() else args[nzchar(names(args))]
    stop(imugap_condition(
      "error",
      format_message(fmt, ...),
      id,
      fields,
      call_obj
    ))
  }
}

#' @title Signal a warning if a condition is met with formatted message
#'
#' @description
#' Evaluates `cond` and if `TRUE`, signals an `imugap_warning` formatted with
#' `format_message()`. The template name is recorded as `id`, and named
#' arguments in `...` are attached as raw fields.
#'
#' @param cond logical expression to evaluate.
#' @param fmt character format string, passed as a template constant so its
#'   name can be recorded as the warning `id`.
#' @param ... additional arguments passed to `format_message()`.
#' @param n frame offset integer specifying call stack depth for call attribution
#'   (default: `1L`). If `n <= 0L`, call attribution is suppressed (`NULL`).
#'
#' @return a logical scalar, indicating whether `cond` evaluated to `TRUE`.
#'
#' @keywords internal
#' @noRd
warn_fmt_if <- function(cond, fmt, ..., n = 1L) {
  cond_val <- isTRUE(cond)
  if (cond_val) {
    call_obj <- if (n > 0L) sys.call(-n) else NULL
    fmt_expr <- substitute(fmt)
    id <- if (is.name(fmt_expr)) as.character(fmt_expr) else NA_character_
    args <- list(...)
    fields <- if (is.null(names(args))) list() else args[nzchar(names(args))]
    warning(imugap_condition(
      "warning",
      format_message(fmt, ...),
      id,
      fields,
      call_obj
    ))
  }
  cond_val
}

#' @title Signal an informational message if a condition is met
#'
#' @description
#' Evaluates `cond` and if `TRUE`, signals an `imugap_message` formatted with
#' `format_message()`, which prints to the console unless suppressed (e.g. with
#' `suppressMessages()`). The template name is recorded as `id`, and named
#' arguments in `...` are attached as raw fields.
#'
#' @param cond logical expression to evaluate.
#' @param fmt character format string, passed as a template constant so its
#'   name can be recorded as the message `id`.
#' @param ... additional arguments passed to `format_message()`.
#'
#' @return a logical scalar, indicating whether `cond` evaluated to `TRUE`.
#'
#' @keywords internal
#' @noRd
inform_fmt_if <- function(cond, fmt, ...) {
  cond_val <- isTRUE(cond)
  if (cond_val) {
    fmt_expr <- substitute(fmt)
    id <- if (is.name(fmt_expr)) as.character(fmt_expr) else NA_character_
    args <- list(...)
    fields <- if (is.null(names(args))) list() else args[nzchar(names(args))]
    message(imugap_condition(
      "message",
      paste0(format_message(fmt, ...), "\n"),
      id,
      fields
    ))
  }
  cond_val
}

# ------------------------------------------------------------------------------
# 2. Checkers & Assertion Error/Warning Templates
# ------------------------------------------------------------------------------

#' @title Integer Column Assertion Error
#' @description Raised when a column contains non-integer values.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_MUST_BE_INTEGER <- "`{name}` column '{col}' must contain integers"

#' @title Missing NA Assertion Error
#' @description Raised when a column contains NA values where disallowed.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_CANNOT_HAVE_NA <- "`{name}` column '{col}' cannot contain NA values"

#' @title Positive Value Assertion Error
#' @description Raised when a column contains values not strictly greater than 0.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_MUST_BE_GT_ZERO <- "`{name}` column '{col}' must contain values > 0"

#' @title Non-Negative Value Assertion Error
#' @description Raised when a column contains values strictly less than 0.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_MUST_BE_GTE_ZERO <- "`{name}` column '{col}' must contain values >= 0"

#' @title Upper Bound Integer Assertion Error
#' @description Raised when column values exceed an upper bound limit.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @param {max_val} maximum allowed integer value.
#' @keywords internal
#' @noRd
ERR_MUST_BE_LTE_MAX <- "`{name}` column '{col}' must contain values <= {max_val}"

#' @title Group Weight Sum Error
#' @description Raised when the weights of a group do not sum to 1.
#' @param {name} table name.
#' @param {col} grouping column name.
#' @param {groups} string list of groups whose weights do not sum to 1.
#' @keywords internal
#' @noRd
ERR_WEIGHT_SUM <- paste0(
  "`{name}` column 'weight' must sum to 1 within each '{col}'; ",
  "the following do not: {groups}"
)

#' @title Missing Required Set Value Error
#' @description Raised when column does not contain all required set values.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_SET_EQUIV_MISSING <- "`{name}` column '{col}' is missing required set values"

#' @title Permitted Set Value Violation Error
#' @description Raised when column contains values outside the permitted set.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_SET_EQUIV_EXTRA <- "`{name}` column '{col}' contains values outside permitted set"

#' @title Parent Set Subset Violation Error
#' @description Raised when column values are not contained in the parent set.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @param {missing} string representation of missing elements.
#' @keywords internal
#' @noRd
ERR_SUBSET_MISSING <- "`{name}` column '{col}' contains values not in parent set: missing {missing}"

#' @title Missing Required Table Columns Error
#' @description Raised when required columns are absent from a table.
#' @param {name} table name or expression.
#' @param {missing} string list of missing column names.
#' @keywords internal
#' @noRd
ERR_MISSING_COLS <- "`{name}` is missing required column(s): {missing}"

#' @title Numeric Column Assertion Error
#' @description Raised when a column is not numeric.
#' @param {name} table name or expression.
#' @param {col} column name.
#' @keywords internal
#' @noRd
ERR_MUST_BE_NUMERIC <- "`{name}` column '{col}' must contain numeric values"

#' @title Unexpected Extra Columns Warning
#' @description Warned when unexpected extra columns are present in a table.
#' @param {name} table name or expression.
#' @param {extra} string list of extra column names.
#' @keywords internal
#' @noRd
MSG_EXTRA_COLS <- "`{name}` contains unexpected extra column(s): {extra}"

#' @title Numeric Argument Assertion Error
#' @description Raised when an argument is not numeric.
#' @param {name} argument name.
#' @keywords internal
#' @noRd
ERR_ARG_MUST_BE_NUMERIC <- "'{name}' must be numeric"

#' @title Argument Minimum Length Assertion Error
#' @description Raised when an argument has zero length.
#' @param {name} argument name.
#' @keywords internal
#' @noRd
ERR_ARG_MIN_LENGTH <- "`length({name})` must be >= 1"

#' @title Argument NA Assertion Error
#' @description Raised when an argument contains NA values.
#' @param {name} argument name.
#' @keywords internal
#' @noRd
ERR_ARG_CANNOT_HAVE_NA <- "'{name}' may not contain NAs"

#' @title Argument Integer Assertion Error
#' @description Raised when an argument contains non-integer numbers.
#' @param {name} argument name.
#' @keywords internal
#' @noRd
ERR_ARG_MUST_BE_INTEGER <- "'{name}' must be integers"

#' @title Argument Positive Value Assertion Error
#' @description Raised when an argument contains non-positive values.
#' @param {name} argument name.
#' @keywords internal
#' @noRd
ERR_ARG_MUST_BE_GT_ZERO <- "'{name}' must be positive"

# ------------------------------------------------------------------------------
# 3. Location Hierarchy Templates
# ------------------------------------------------------------------------------

#' @title Location ID NA Error
#' @description Raised when `loc_id` column contains NA values.
#' @param {n_nas} count of NA values.
#' @param {rows} string list of row indices containing NA.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_NA_ID <- paste0(
  "`locations` column 'loc_id' cannot contain NA values; ",
  "found {n_nas} NA value(s) at row(s): {rows}; ",
  "use `subset(locations, is.na(loc_id))` to resolve invalid entries"
)

#' @title Duplicate Location ID Error
#' @description Raised when location identifiers are not unique.
#' @param {n_duplicates} count of duplicate IDs.
#' @param {duplicates} string list of duplicate location IDs.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_UNIQUE_IDS <- paste0(
  "`locations` column 'loc_id' must contain unique values; ",
  "found {n_duplicates} duplicate(s): {duplicates}; ",
  "use `subset(locations, duplicated(loc_id) | duplicated(loc_id, fromLast = TRUE))` ",
  "to resolve invalid entries"
)

#' @title Single Root Location Hierarchy Error
#' @description Raised when location hierarchy does not have exactly one root.
#' @param {n_roots} number of candidate root locations found.
#' @param {details} details string with candidate root names if any.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_SINGLE_ROOT <- paste0(
  "`locations` must have exactly one root location; found {n_roots}{details}; ",
  "use `subset(locations, is.na(parent_id))` to inspect candidate root entries"
)

#' @title Root Details Sub-string
#' @description Details suffix for multiple root locations in `locations`.
#' @param {roots} string list of candidate root locations.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_ROOT_DETAILS <- ": {roots}"

#' @title Location Hierarchy Cycle Error
#' @description Raised when cycles are detected in the location hierarchy.
#' @param {n_locations} number of unassigned locations in cycle(s).
#' @param {locations} string list of unassigned location IDs.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_NO_CYCLES <- paste0(
  "`locations` hierarchy cannot contain cycles; found {n_locations} location(s) ",
  "in cycle(s): {locations}"
)

#' @title Single Child Chain Invariant Error
#' @description Raised when a location node has exactly 1 offspring.
#' @param {n_locations} number of parent locations with 1 offspring.
#' @param {locations} string list of parent location IDs.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_OFFSPRING_COUNT <- paste0(
  "`locations` each location must have either 0 or strictly greater than 1 offspring; ",
  "found {n_locations} location(s) with exactly 1 offspring: {locations}; ",
  "use `subset(locations, parent_id %in% c({locations}))` to resolve single-child chains"
)

#' @title Location Population Column Numeric Error
#' @description Raised when `locations` column 'population' is not numeric.
#' @param {class} actual class of population column.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_POP_NUMERIC <- paste0(
  "`locations` column 'population' must be numeric; found class '{class}'"
)

#' @title Location Population Positive Error
#' @description Raised when non-NA values in `population` are not strictly positive numbers.
#' @param {n_invalid} count of non-positive or non-finite population entries.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_POP_POSITIVE <- paste0(
  "`locations` column 'population' must contain strictly positive numbers; ",
  "found {n_invalid} invalid value(s); ",
  "use `subset(locations, !is.na(population) & (population <= 0 | !is.finite(population)))` ",
  "to resolve invalid entries"
)

#' @title Location Leaf Population NA Error
#' @description Raised when leaf location nodes have missing population values.
#' @param {n_locations} number of leaf locations with NA population.
#' @param {locations} string list of leaf location IDs.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_POP_LEAF_NA <- paste0(
  "`locations` leaf location(s) cannot have missing ('NA') population values; ",
  "found {n_locations} leaf location(s) with NA: {locations}; ",
  "use `subset(locations, !loc_id %in% parent_id & is.na(population))` ",
  "to inspect invalid leaf entries"
)

#' @title Location Population Child Sum Mismatch Error
#' @description Raised when child location populations do not sum to parent location population.
#' @param {pid} parent location ID.
#' @param {child_sum} sum of child location populations.
#' @param {parent_pop} parent location population.
#' @keywords internal
#' @noRd
ERR_LOCATIONS_POP_SUM_MISMATCH <- paste0(
  "`locations` child location populations for parent '{pid}' sum to {child_sum}, ",
  "which does not equal parent population {parent_pop} (halted on first mismatch; ",
  "additional mismatches may be present); ",
  "use `subset(locations, loc_id == '{pid}' | parent_id == '{pid}')` ",
  "to resolve population mismatch"
)

# ------------------------------------------------------------------------------
# 4. Observation Data Templates
# ------------------------------------------------------------------------------

#' @title Observation ID NA Error
#' @description Raised when `obs_id` column contains NA values.
#' @param {n_nas} count of NA values.
#' @param {rows} string list of row indices containing NA.
#' @keywords internal
#' @noRd
ERR_OBS_NA_ID <- paste0(
  "`observations` column 'obs_id' cannot contain NA values; ",
  "found {n_nas} NA value(s) at row(s): {rows}; ",
  "use `subset(observations, is.na(obs_id))` to resolve invalid entries"
)

#' @title Duplicate Observation ID Error
#' @description Raised when `obs_id` values are not unique.
#' @param {n_duplicates} count of duplicate IDs.
#' @param {duplicates} string list of duplicate observation IDs.
#' @keywords internal
#' @noRd
ERR_OBS_DUP_ID <- paste0(
  "`observations` column 'obs_id' must contain unique values; ",
  "found {n_duplicates} duplicate(s): {duplicates}; ",
  "use `subset(observations, duplicated(obs_id) | duplicated(obs_id, fromLast = TRUE))` ",
  "to resolve invalid entries"
)

#' @title Observation Positive Greater Than Sample Size Error
#' @description Raised when `positive` count exceeds `sample_n`.
#' @param {n_rows} number of invalid rows.
#' @param {obs_ids} string list of invalid observation IDs.
#' @keywords internal
#' @noRd
ERR_OBS_POS_GT_SAMPLE <- paste0(
  "`observations` column 'positive' must be <= 'sample_n'; ",
  "found {n_rows} invalid row(s) with obs_id: {obs_ids}; ",
  "use `subset(observations, positive > sample_n)` to resolve invalid entries"
)

#' @title Censored Column Numeric Error
#' @description Raised when `censored` column is non-numeric.
#' @keywords internal
#' @noRd
ERR_OBS_CENSORED_NUMERIC <- "`observations` column 'censored' must contain numeric values"

#' @title Censored Column Values Error
#' @description Raised when `censored` column contains values other than NA, 0, or 1.
#' @keywords internal
#' @noRd
ERR_OBS_CENSORED_VALUES <- paste0(
  "`observations` column 'censored' must contain NA (uncensored), ",
  "0 (left-censored), or 1 (right-censored); ",
  "use `subset(observations, !is.na(censored) & censored != 0 & censored != 1)` ",
  "to resolve invalid entries"
)

# ------------------------------------------------------------------------------
# 5. Populations & Dose Schedule Validation Templates
# ------------------------------------------------------------------------------

#' @title Missing Weight Column Error
#' @description Raised when `populations` lacks `weight` and has duplicate `obs_id`.
#' @keywords internal
#' @noRd
ERR_POP_MISSING_WEIGHT_COL <- paste0(
  "`populations` is missing required column(s): 'weight' ",
  "(required when observations contain multiple sub-groups); ",
  "use `subset(populations, duplicated(obs_id))` to inspect duplicate observation entries"
)

#' @title Maximum Layer Observation Requirement Error
#' @description Raised when no observations exist at the deepest location layer.
#' @param {max_depth} integer depth of the deepest location layer.
#' @keywords internal
#' @noRd
ERR_POP_MAX_LAYER_OBS <- paste0(
  "`populations` must contain at least one observation at the ",
  "maximum location layer depth ({max_depth})"
)

#' @title Dose Exceeds Schedule Limit Error
#' @description Raised when `populations` contains dose values exceeding `dose_schedule` length.
#' @param {n_doses} length of dose schedule / maximum configured doses.
#' @param {max_dose} maximum dose value found in `populations`.
#' @keywords internal
#' @noRd
ERR_POP_DOSE_EXCEEDS_SCHED <- paste0(
  "maximum dose is {n_doses} (`dose_schedule` length == {n_doses}), but `populations` contains ",
  "dose(s) exceeding this limit (found max dose {max_dose}); ",
  "use `subset(populations, dose > {n_doses})` or configure ",
  "`imugap_options(dose_schedule = ...)` to resolve invalid entries"
)

#' @title Dose Age Incompatibility Error
#' @description Raised when observations for a dose have all ages <= dose changepoint age.
#' @param {dose} dose number.
#' @param {sched_age} eligibility age for the dose in `dose_schedule`.
#' @keywords internal
#' @noRd
ERR_POP_DOSE_INCOMPATIBLE <- paste0(
  "dose {dose} requires age > {sched_age} (`dose_schedule[{dose}] == {sched_age}`), but ",
  "`populations` contains observations where all ages are <= {sched_age}; ",
  "use `subset(populations, dose == {dose} & age <= {sched_age})` or configure ",
  "`imugap_options(dose_schedule = ...)` to resolve invalid entries"
)

#' @title Final Dose Unobserved Error
#' @description Raised when final dose in `dose_schedule` is unobserved in `populations`.
#' @param {n_doses} final dose number.
#' @keywords internal
#' @noRd
ERR_DOSE_FINAL_NOT_OBSERVED <- paste0(
  "maximum dose ({n_doses}) must be observed in `populations`; ",
  "configure `imugap_options(dose_schedule = ...)` to match observed doses"
)

#' @title Population Options Override Max Dose Warning
#' @description
#' Raised when both `imugap_opts` and `max_dose` are supplied to
#' `canonicalize_populations()`.
#' @param {max_dose} supplied `max_dose` value being overridden.
#' @keywords internal
#' @noRd
MSG_POP_OPTS_OVERRIDE_MAX_DOSE <- paste0(
  "`imugap_opts` is overriding `max_dose` value ({max_dose})"
)

#' @title Uninformative Censored Observations Dropped Warning
#' @description
#' Signaled when `canonicalize_observations()` drops uninformative censored
#' endpoints (left-censored with `positive == sample_n` or right-censored with
#' `positive == 0`).
#' @param {n_dropped} number of dropped observation rows.
#' @param {obs_ids} comma-separated string of dropped `obs_id` values.
#' @keywords internal
#' @noRd
MSG_OBS_UNINFORMATIVE_DROPPED <- paste0(
  "dropping {n_dropped} uninformative censored observation(s) ",
  "(left-censored with `positive == sample_n` or right-censored with ",
  "`positive == 0`): {obs_ids}"
)

#' @title Orphaned Populations Dropped Warning
#' @description
#' Signaled when `canonicalize_populations()` drops population rows whose
#' `obs_id` lacks a corresponding observation (e.g., after uninformative
#' observations are dropped).
#' @param {n_dropped} number of dropped population rows.
#' @param {obs_ids} comma-separated string of orphaned `obs_id` values.
#' @keywords internal
#' @noRd
MSG_POP_ORPHANED_DROPPED <- paste0(
  "dropping {n_dropped} population row(s) lacking corresponding ",
  "observations: {obs_ids}"
)


# ------------------------------------------------------------------------------
# 6. Target Construction & Canonicalization Templates
# ------------------------------------------------------------------------------

#' @title Target Invalid Dose Value Error
#' @description Raised when target `dose` values fall outside 1..n_doses.
#' @param {n_doses} maximum dose in fitted model.
#' @param {rows} string list of invalid row indices.
#' @keywords internal
#' @noRd
ERR_TARGET_INVALID_DOSE <- paste0(
  "`target` column 'dose' must contain values between 1 and ",
  "fit$data$n_doses ({n_doses}); invalid row(s): {rows}; ",
  "use `subset(target, dose < 1 | dose > {n_doses})` to resolve invalid entries"
)

#' @title Target Invalid Age Value Error
#' @description Raised when target `age` values fall outside 1..n_yr.
#' @param {n_yr} maximum age in fitted model.
#' @param {rows} string list of invalid row indices.
#' @keywords internal
#' @noRd
ERR_TARGET_INVALID_AGE <- paste0(
  "`target` column 'age' must contain values between 1 and ",
  "fit$data$n_yr ({n_yr}); invalid row(s): {rows}; ",
  "use `subset(target, age < 1 | age > {n_yr})` to resolve invalid entries"
)

#' @title Target Invalid Cohort Value Error
#' @description Raised when target `cohort` values fall outside 1..n_cohort.
#' @param {n_cohort} maximum cohort in fitted model.
#' @param {rows} string list of invalid row indices.
#' @keywords internal
#' @noRd
ERR_TARGET_INVALID_COHORT <- paste0(
  "`target` column 'cohort' must contain values between 1 and ",
  "fit$data$n_cohort ({n_cohort}); invalid row(s): {rows}; ",
  "use `subset(target, cohort < 1 | cohort > {n_cohort})` to resolve invalid entries"
)

# ------------------------------------------------------------------------------
# 7. Helper Function Templates (create_observation_populations, create_target)
# ------------------------------------------------------------------------------

#' @title Target Observation ID Correspondence Error
#' @description
#' Raised when target `obs_c_id` does not correspond one-to-one with `obs_id`.
#' @keywords internal
#' @noRd
ERR_TARGET_INVALID_OBS_C_ID <- paste0(
  "`target` column 'obs_c_id' must correspond one-to-one with column 'obs_id'"
)

#' @title Target Observation ID Error
#' @description Raised when target `obs_id` contains NAs.
#' @keywords internal
#' @noRd
ERR_TARGET_INVALID_OBS_ID <- "`target` column 'obs_id' must not contain NA values"

#' @title Target Observation Location and Dose Error
#' @description
#' Raised when a target observation combines several locations or doses, which
#' the prediction output (one location and dose per observation) cannot represent.
#' @param {obs_c_id} string list of offending observations.
#' @keywords internal
#' @noRd
ERR_TARGET_OBS_LOC_DOSE <- paste0(
  "each `target` observation ('obs_c_id') must have a single 'loc_id' and 'dose'; ",
  "the following do not: {obs_c_id}"
)

#' @title Target Observation Ages Error
#' @description
#' Raised when a target observation's ages repeat or skip, so that they are not a
#' contiguous age group.
#' @param {obs_c_id} string list of offending observations.
#' @keywords internal
#' @noRd
ERR_TARGET_OBS_AGES <- paste0(
  "each `target` observation ('obs_c_id') must cover a contiguous range of distinct ages; ",
  "the following do not: {obs_c_id}"
)

#' @title Target Observation Cohorts Error
#' @description
#' Raised when a target observation's cohorts are not those of a snapshot in time
#' (`cohort + age` constant).
#' @param {obs_c_id} string list of offending observations.
#' @keywords internal
#' @noRd
ERR_TARGET_OBS_COHORTS <- paste0(
  "each `target` observation ('obs_c_id') must be a snapshot in time, with 'cohort' + 'age' ",
  "constant across its rows; the following are not: {obs_c_id}"
)

#' @title Target Age Weight Error
#' @description
#' Raised when a `create_target()` weight function does not give a positive, finite
#' weight for every age in the age ranges.
#' @param {ages} string list of the offending ages.
#' @keywords internal
#' @noRd
ERR_TARGET_AGE_WEIGHT <- paste0(
  "`weight` as a function of age must give one positive, finite weight for every age in the ",
  "age ranges; the following ages do not have one: {ages}"
)

#' @title Target Weight List Error
#' @description
#' Raised when a `create_target()` weight list does not have the right number of entries.
#' @param {mode} target creation mode.
#' @param {n_entries} number of weight entries required.
#' @keywords internal
#' @noRd
ERR_TARGET_WEIGHT_LIST <- paste0(
  "in '{mode}' mode, `weight` must be a function of age or a list with one numeric vector ",
  "for each of the {n_entries} age range(s) (recycling exactly, in 'recycle' mode)"
)

#' @title Target Weight Points Error
#' @description
#' Raised when `create_target()` weight list entries do not give a positive, finite weight
#' for each whole age in their age range.
#' @param {entries} positions of the offending observations.
#' @keywords internal
#' @noRd
ERR_TARGET_WEIGHT_POINTS <- paste0(
  "each `weight` entry must be positive, finite numbers, one for each whole age in its age ",
  "range; the following target observation(s) do not have that: {entries}"
)

#' @title Target Empty Age Range Error
#' @description Raised when a `create_target()` age range contains no whole age.
#' @param {rows} 1-based positions of the offending age ranges.
#' @keywords internal
#' @noRd
ERR_TARGET_RANGE_EMPTY <- paste0(
  "each age range must contain at least one whole age; ",
  "offending position(s): {rows}"
)

#' @title Target Age Range Error
#' @description Raised when `create_target()` `age_min` is not strictly less than `age_max`.
#' @param {rows} 1-based positions of the offending age ranges.
#' @keywords internal
#' @noRd
ERR_TARGET_AGE_RANGE <- paste0(
  "`age_min` must be strictly less than `age_max`; ",
  "offending position(s): {rows}"
)

#' @title Target Uniform Weights Message
#' @description
#' Signaled when `create_target()` mixes the ages within age ranges with uniform weights.
#' @param {n_obs} number of observations spanning more than one age.
#' @keywords internal
#' @noRd
MSG_TARGET_UNIFORM_WEIGHTS <- paste0(
  "weighting the ages within {n_obs} target observation(s) uniformly, as population sizes by ",
  "age are assumed equal; to weight them differently, supply `weight`"
)

#' @title Target Weights Normalized Message
#' @description
#' Signaled when `create_target()` normalizes supplied weights to sum to 1.
#' @param {n_obs} number of observations with weights that did not sum to 1.
#' @keywords internal
#' @noRd
MSG_TARGET_WEIGHTS_NORMALIZED <- paste0(
  "normalizing `weight` to sum to 1 within {n_obs} target observation(s)"
)

#' @title Target Reused Arguments Message
#' @description
#' Signaled when `create_target()` in 'strict' mode reuses length-1 arguments for every
#' observation.
#' @param {args} string list of the arguments reused.
#' @param {n_rows} number of target observations.
#' @keywords internal
#' @noRd
MSG_TARGET_REUSED_ARGS <- paste0(
  "using the single value of {args} for all {n_rows} target observations"
)

#' @title Target Unknown Location Error
#' @description Raised when target `loc_id` values do not exist in the fitted model locations.
#' @param {invalid_locs} string list of unknown location IDs.
#' @keywords internal
#' @noRd
ERR_TARGET_INVALID_LOCS <- paste0(
  "`target` column 'loc_id' must all exist in `fit$locations`; ",
  "invalid location(s): {invalid_locs}; ",
  "use `subset(target, !(loc_id %in% fit$locations$loc_id))` to resolve invalid entries"
)

#' @title Missing Mode Columns Error
#' @description Raised when required columns for helper mode are missing.
#' @param {mode} mode name.
#' @param {required} string list of required column names.
#' @param {missing} string list of missing column names.
#' @keywords internal
#' @noRd
ERR_HELP_MODE_MISSING_COLS <- paste0(
  "mode '{mode}' requires column(s): {required}; missing from combination of ",
  "`observations` and '...': {missing}"
)

#' @title Duplicate Mode Columns Error
#' @description Raised when columns are specified in both `observations` and `...`.
#' @param {cols} string list of duplicated column names.
#' @keywords internal
#' @noRd
ERR_HELP_MODE_DUP_COLS <- paste0(
  "the following column(s) are specified in both `observations` ",
  "and '...': {cols}"
)

#' @title Age Range Min-Max Error
#' @description Raised when `age_min` is not strictly less than `age_max`.
#' @keywords internal
#' @noRd
ERR_HELP_AGE_MIN_MAX <- paste0(
  "`age_min` must be strictly less than `age_max`; ",
  "use `subset(observations, age_min >= age_max)` to resolve invalid entries"
)

#' @title Missing Vector Inputs Error
#' @description Raised when vector inputs are incomplete for target creation.
#' @keywords internal
#' @noRd
ERR_HELP_VEC_INPUTS_MISSING <- paste0(
  "`age_min`, `cohort`, and `dose` must be supplied when ",
  "`location` is a vector"
)

#' @title Age Max Length Error
#' @description Raised when `age_max` does not have the same length as `age_min`.
#' @param {n_age_min} length of `age_min`.
#' @param {n_age_max} length of `age_max`.
#' @keywords internal
#' @noRd
ERR_HELP_AGE_MAX_LEN <- paste0(
  "`age_max` must have the same length as `age_min` ({n_age_min}); ",
  "it has length {n_age_max}"
)

#' @title Vector Inputs NA Error
#' @description Raised when vector arguments contain NA values.
#' @param {args} string list of arguments containing NA.
#' @keywords internal
#' @noRd
ERR_HELP_VEC_INPUTS_NA <- "arguments cannot contain NA values; the following do: {args}"

#' @title Vector Inputs Zero Length Error
#' @description Raised when vector arguments have length zero.
#' @param {args} string list of arguments with length zero.
#' @keywords internal
#' @noRd
ERR_HELP_VEC_INPUTS_ZERO_LEN <- "arguments cannot have length zero; the following do: {args}"

#' @title Strict Mode Length Mismatch Error
#' @description Raised when vector arguments differ in length in 'strict' mode.
#' @keywords internal
#' @noRd
ERR_HELP_STRICT_MODE_LEN <- paste0(
  "all arguments must have the same length, or length 1, in 'strict' mode"
)

#' @title Snapshot Mode Single Cohort Error
#' @description Raised when `cohort` is not a single value in 'snapshot' mode.
#' @keywords internal
#' @noRd
ERR_HELP_SNAP_COHORT_SINGLE <- "`cohort` must be a single reference value in 'snapshot' mode"

# ------------------------------------------------------------------------------
# 8. Options, Stan, and Model Configuration Templates
# ------------------------------------------------------------------------------

#' @title Degrees of Freedom Option Error
#' @description Raised when `df` is not a single positive integer.
#' @keywords internal
#' @noRd
ERR_OPT_DF_SINGLE <- "`df` must be a single positive integer"

#' @title Dose Schedule Option Error
#' @description Raised when `dose_schedule` is not an ascending vector of positive integers.
#' @keywords internal
#' @noRd
ERR_OPT_DOSE_SCHEDULE <- "`dose_schedule` must be an ascending vector of positive integers"

#' @title Unknown Model Option Error
#' @description Raised when an unrecognized model formulation is requested.
#' @param {model} requested model name.
#' @keywords internal
#' @noRd
ERR_OPT_UNKNOWN_MODEL <- "`imugap_opts` unknown model '{model}'"

#' @title Compute Log-Likelihood Option Error
#' @description Raised when `compute_log_lik` is not a single logical value.
#' @keywords internal
#' @noRd
ERR_OPT_COMPUTE_LOG_LIK <- "`compute_log_lik` must be a single logical value"

#' @title Incompatible Guesser and Link Error
#' @description Raised when an initial shift guesser is incompatible with the specified link.
#' @param {guesser} specified guesser method.
#' @param {link} specified link formulation.
#' @keywords internal
#' @noRd
ERR_OPT_GUESSER_LINK <- "guesser '{guesser}' is incompatible with link '{link}'"

#' @title Invalid Stan Options Class Error
#' @description Raised when `stan_opts` was not generated by [stan_options()].
#' @keywords internal
#' @noRd
ERR_STAN_OPTS_CLASS <- "`stan_opts` must be created by stan_options()"

#' @title Invalid imuGAP Options Class Error
#' @description Raised when `imugap_opts` was not generated by [imugap_options()].
#' @keywords internal
#' @noRd
ERR_IMUGAP_OPTS_CLASS <- "`imugap_opts` must be created by imugap_options()"

#' @title Auto-selected Link Function Message
#' @description Emitted when `link = "auto"` is dynamically resolved based on input data.
#' @param {link} selected link formulation.
#' @param {reason} rationale for selection.
#' @keywords internal
#' @noRd
MSG_LINK_AUTO_RESOLVED <- "auto-selected link '{link}': {reason}"

# ------------------------------------------------------------------------------
# 9. Fitting, Prediction, S3 Methods, & Interval Schedule Templates
# ------------------------------------------------------------------------------

#' @title Invalid imugap_fit Class Error
#' @description Raised when an object is not of class `imugap_fit`.
#' @param {name} variable or argument name.
#' @keywords internal
#' @noRd
ERR_NOT_IMUGAP_FIT <- "`{name}` must be an object of class 'imugap_fit'"

#' @title Unavailable Fit Model Error
#' @description Raised when a fit was made with a Stan model this package version does not have.
#' @param {model_name} Stan model name recorded on the fit.
#' @keywords internal
#' @noRd
ERR_FIT_MODEL_UNAVAILABLE <- paste0(
  "This fit used the Stan model '{model_name}', which this version of imuGAP does not provide; ",
  "refit it with `sampling()`"
)

#' @title Unreliable Fit Warning
#' @description Signaled by `sampling()` when a fit fails a required
#'   convergence check (class `imugap_convergence_warning`).
#' @param {problems} the failing checks, with their values and targets.
#' @param {advice} what to try next.
#' @keywords internal
#' @noRd
MSG_FIT_UNRELIABLE <- paste0(
  "the fit may be unreliable: {problems}. {advice} ",
  "See check_fit() for all checks."
)

#' @title Fit Diagnostics Failure Warning
#' @description Signaled by `sampling()` when the convergence checks cannot be
#'   computed (class `imugap_diagnostics_failed`); the fit is still returned.
#' @param {reason} the underlying error message.
#' @keywords internal
#' @noRd
MSG_FIT_DIAGNOSTICS_FAILED <- "could not compute fit diagnostics: {reason}"

#' @title Invalid imugap_predict Class Error
#' @description Raised when an object is not of class `imugap_predict`.
#' @param {name} variable or argument name.
#' @keywords internal
#' @noRd
ERR_NOT_IMUGAP_PREDICT <- "`{name}` must be an object of class 'imugap_predict'"

#' @title Posterior Size Single Value Error
#' @description Raised when `posterior_size` has length != 1.
#' @keywords internal
#' @noRd
ERR_POSTERIOR_SIZE_SINGLE <- "`posterior_size` must be a single value"

#' @title Posterior Size Exceeds Draws Error
#' @description Raised when `posterior_size` exceeds total available posterior draws.
#' @param {posterior_size} requested draw count.
#' @param {n_draws} available draw count in fit.
#' @keywords internal
#' @noRd
ERR_POSTERIOR_SIZE_EXCEEDS <- paste0(
  "`posterior_size` ({posterior_size}) exceeds the {n_draws} available posterior ",
  "draws in `object`"
)

#' @title Subset Non-Logical Error
#' @description Raised when `subset` expression does not evaluate to logical.
#' @keywords internal
#' @noRd
ERR_SUBSET_NOT_LOGICAL <- "`subset` must be a logical vector"

#' @title Posterior Size Chain Multiple Warning
#' @description Warned when `posterior_size` is rounded up to a multiple of chain count.
#' @param {posterior_size} requested draw count.
#' @param {n_chains} number of MCMC chains.
#' @param {adjusted_size} rounded draw count used.
#' @keywords internal
#' @noRd
MSG_POSTERIOR_SIZE_ROUNDED <- paste0(
  "`posterior_size` ({posterior_size}) is not a multiple of the {n_chains} chains; ",
  "using {adjusted_size} draws instead"
)

#' @title Subsample Posterior Adequacy Warning
#' @description Warned when predicting on a sub-sample of posterior draws.
#' @param {posterior_size} number of sub-sampled draws used.
#' @keywords internal
#' @noRd
MSG_POSTERIOR_SUBSAMPLE_WARN <- paste0(
  "predict() is using a sub-sample of {posterior_size} posterior draws and does ",
  "not check whether it is adequate (chain mixing, effective sample ",
  "size); verify sufficiency statistics yourself"
)

#' @title Empty Dose Schedule Error
#' @description Raised when `dose_schedule` vector has length 0.
#' @keywords internal
#' @noRd
ERR_DOSE_SCHEDULE_EMPTY <- "`dose_schedule` must not be empty"

#' @title Dose Schedule Out of Bounds Error
#' @description Raised when `dose_schedule` contains no changepoints within 1..max_age.
#' @param {max_age} maximum observed age.
#' @keywords internal
#' @noRd
ERR_DOSE_SCHED_OOB <- "`dose_schedule` contains no changepoints within 1..{max_age}"

#' @title Empty Ages Vector Error
#' @description Raised when `ages` vector is empty or all NA.
#' @keywords internal
#' @noRd
ERR_AGES_EMPTY <- "`ages` must not be empty"

#' @title Ages Out of Bounds Error
#' @description Raised when `ages` contains no valid ages within 1..max_age.
#' @param {max_age} maximum observed age.
#' @keywords internal
#' @noRd
ERR_AGES_OOB <- "`ages` contains no valid ages within 1..{max_age}"

#' @title Loo Package Not Installed Error
#' @description Raised when `loo()` is called on an `imugap_fit` but the `loo` package is missing.
#' @keywords internal
#' @noRd
ERR_LOO_NOT_INSTALLED <- paste0(
  "The 'loo' package is required for loo.imugap_fit(); ",
  "please install it with install.packages('loo')"
)

#' @title Target Deprecated Age Warning
#' @description Signaled when `create_target()` receives the deprecated `age` argument.
#' @keywords internal
#' @noRd
MSG_TARGET_AGE_DEPRECATED <- paste0(
  "`create_target()` argument `age` is deprecated; use `age_min` (and optionally `age_max`)"
)

#' @title Target Deprecated Age With Age Min Error
#' @description Raised when `create_target()` receives both `age` and `age_min`.
#' @keywords internal
#' @noRd
ERR_TARGET_AGE_DEPRECATED_BOTH <- paste0(
  "supply only `age_min`, not both it and the deprecated `age`"
)

#' @title Target Recycled Arguments Message
#' @description
#' Signaled when `create_target()` in 'recycle' mode extends arguments to the number of
#' observations.
#' @param {args} string list of the arguments extended.
#' @param {n_rows} number of target observations.
#' @keywords internal
#' @noRd
MSG_TARGET_RECYCLED_ARGS <- paste0(
  "recycling {args} out to all {n_rows} target observations"
)

#' @title Target Deprecated Error Mode Warning
#' @description Signaled when `create_target()` receives the deprecated mode 'error'.
#' @keywords internal
#' @noRd
MSG_TARGET_MODE_DEPRECATED <- paste0(
  "`create_target()` mode 'error' is deprecated; use 'strict'"
)

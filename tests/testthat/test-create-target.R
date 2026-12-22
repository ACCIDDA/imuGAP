# Setup mock fit object for create_target validation
make_mock_fit <- function() {
  fit <- list(
    locations = data.frame(
      loc_id = c("state", "cnty1", "cnty2", "schlA", "schlB"),
      loc_c_id = 1:5
    ),
    data = list(
      n_doses = 2L,
      n_yr = 5L,
      n_cohort = 10L
    )
  )
  class(fit) <- "imugap_fit"
  fit
}

test_that("create_target builds a grid with mode='strict'", {
  # Successful case
  res <- create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L),
    cohort = c(5L, 6L),
    dose = c(1L, 2L),
    mode = "strict"
  )

  expect_s3_class(res, "data.table")
  expect_equal(
    names(res),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight")
  )
  expect_equal(res$obs_c_id, 1:2)
  expect_equal(res$loc_id, c("schlA", "schlB"))
  expect_equal(res$weight, c(1, 1))

  # Length mismatch case
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(2L, 3L, 4L),
      cohort = c(5L, 6L),
      dose = c(1L, 2L),
      mode = "strict"
    ),
    err_pattern(ERR_HELP_STRICT_MODE_LEN)
  )

  # Zero length cases
  expect_error(
    create_target(
      location = character(0),
      age_min = c(2L),
      cohort = c(5L),
      dose = c(1L),
      mode = "strict"
    ),
    "arguments cannot have length zero; the following do: location"
  )

  expect_error(
    create_target(
      location = character(0),
      age_min = integer(0),
      cohort = c(5L),
      dose = c(1L),
      mode = "strict"
    ),
    "arguments cannot have length zero; the following do: location, age_min"
  )

  # Missing arguments case
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      mode = "strict"
    ),
    "`age_min`, `cohort`, and `dose` must be supplied"
  )

  # NA cases
  expect_error(
    create_target(
      location = c("schlA", NA),
      age_min = c(2L),
      cohort = c(5L),
      dose = c(1L),
      mode = "strict"
    ),
    "arguments cannot contain NA values; the following do: location"
  )

  expect_error(
    create_target(
      location = c("schlA"),
      age_min = c(NA_integer_),
      cohort = c(NA_integer_),
      dose = c(1L),
      mode = "strict"
    ),
    "arguments cannot contain NA values; the following do: age_min, cohort"
  )
})

test_that("create_target builds a grid with mode='enumerate'", {
  res <- create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L),
    cohort = c(5L),
    dose = c(1L, 2L),
    mode = "enumerate"
  )

  # Total combinations = 2 (locations) * 2 (ages) * 1 (cohort) * 2 (doses) = 8
  expect_equal(nrow(res), 8)
  expect_equal(res$obs_c_id, 1:8)
  expect_true(all(res$weight == 1.0))
  expect_setequal(res$loc_id, c("schlA", "schlB"))

  # Test with all arguments having length > 1
  res_multi <- create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L),
    cohort = c(5L, 6L),
    dose = c(1L, 2L),
    mode = "enumerate"
  )

  # Total combinations = 2 * 2 * 2 * 2 = 16
  expect_equal(nrow(res_multi), 16)
  expect_equal(res_multi$obs_c_id, 1:16)
  expect_true(all(res_multi$weight == 1.0))
  expect_setequal(res_multi$cohort, c(5L, 6L))
})

test_that("create_target builds a grid with mode='recycle'", {
  res <- suppressMessages(create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L, 4L),
    cohort = c(5L),
    dose = c(1L, 2L),
    mode = "recycle"
  ))

  # LCM of 2, 3, 1, 2 is 6
  expect_equal(nrow(res), 6)
  expect_equal(res$obs_c_id, 1:6)
  expect_equal(res$loc_id, rep(c("schlA", "schlB"), 3))
  expect_equal(res$age, rep(c(2L, 3L, 4L), 2))
  expect_equal(res$dose, rep(c(1L, 2L), 3))
})

test_that("canonicalize_target normalizes a plain data.frame target", {
  fit <- make_mock_fit()
  df_loc <- data.frame(
    loc_id = c("schlA", "schlB"),
    age = c(1L, 2L),
    cohort = c(3L, 4L),
    dose = c(1L, 2L)
  )

  # Successful case: fills obs_c_id/weight, validates, and adds loc_c_id
  res <- canonicalize_target(df_loc, fit)
  expect_s3_class(res, "data.table")
  expect_equal(
    names(res),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight", "loc_c_id")
  )
  expect_equal(res$obs_c_id, 1:2)
  expect_equal(res$weight, c(1, 1))

  # Error when required columns are missing
  bad_df <- df_loc[, c("loc_id", "age")]
  expect_error(
    canonicalize_target(bad_df, fit),
    "missing required column"
  )
})

test_that("canonicalize_target validates custom obs_c_id, weight, and obs_id columns", {
  fit <- make_mock_fit()
  df_custom <- data.frame(
    loc_id = c("schlA", "schlB"),
    age = c(1L, 2L),
    cohort = c(3L, 4L),
    dose = c(1L, 2L),
    obs_c_id = 1:2,
    weight = c(1, 1)
  )
  res <- canonicalize_target(df_custom, fit)
  expect_equal(res$obs_c_id, 1:2)
  expect_equal(res$weight, c(1, 1))

  # obs_c_id must number the observations consecutively from 1
  df_bad_id <- df_custom
  df_bad_id$obs_c_id <- c(1, 3)
  expect_error(
    canonicalize_target(df_bad_id, fit),
    err_pattern(ERR_SET_EQUIV_MISSING, name = "target", col = "obs_c_id")
  )

  # weights must be positive, without NAs
  df_bad_wt <- df_custom
  df_bad_wt$weight <- c(1, -2)
  expect_error(
    canonicalize_target(df_bad_wt, fit),
    err_pattern(ERR_MUST_BE_GT_ZERO, name = "target", col = "weight")
  )

  df_na_wt <- df_custom
  df_na_wt$weight <- c(1, NA_real_)
  expect_error(
    canonicalize_target(df_na_wt, fit),
    err_pattern(ERR_CANNOT_HAVE_NA, name = "target", col = "weight")
  )

  df_big_wt <- df_custom
  df_big_wt$weight <- c(1, 2)
  expect_error(
    canonicalize_target(df_big_wt, fit),
    err_pattern(ERR_WEIGHT_SUM, name = "target", col = "obs_c_id", groups = "2")
  )

  # an observation's weights must sum to 1
  df_short_wt <- df_custom
  df_short_wt$weight <- c(0.5, 1)
  err_sum <- expect_error(
    canonicalize_target(df_short_wt, fit),
    err_pattern(ERR_WEIGHT_SUM, name = "target", col = "obs_c_id", groups = "1")
  )
  expect_equal(err_sum$fields$groups, 1L)

  # obs_id: no NAs
  df_na_obs <- df_custom
  df_na_obs$obs_id <- c("o1", NA)
  expect_error(
    canonicalize_target(df_na_obs, fit),
    err_pattern(ERR_TARGET_INVALID_OBS_ID)
  )
})

test_that("canonicalize_target combines rows sharing an obs_id into one observation", {
  fit <- make_mock_fit()
  # one age group (ages 3 and 2, a snapshot) interleaved with a single population
  df_group <- data.frame(
    loc_id = c("schlA", "schlB", "schlA"),
    age = c(3L, 1L, 2L),
    cohort = c(4L, 6L, 5L),
    dose = 1L,
    weight = c(0.25, 1, 0.75),
    obs_id = c("grp", "single", "grp")
  )
  res <- canonicalize_target(df_group, fit)

  # observations are numbered by first appearance, with rows sorted by observation
  expect_equal(res$obs_c_id, c(1L, 1L, 2L))
  expect_equal(res$obs_id, c("grp", "grp", "single"))
  expect_equal(res$age, c(3L, 2L, 1L))
  expect_equal(
    names(res),
    c(
      "obs_c_id",
      "loc_id",
      "age",
      "cohort",
      "dose",
      "weight",
      "obs_id",
      "loc_c_id"
    )
  )

  # the input is not modified
  expect_false("obs_c_id" %in% names(df_group))
  dt_group <- data.table::as.data.table(df_group)
  canonicalize_target(dt_group, fit)
  expect_false("obs_c_id" %in% names(dt_group))

  # obs_c_id given alongside obs_id may number the observations in any order
  df_reordered <- df_group
  df_reordered$obs_c_id <- c(2L, 1L, 2L)
  res_reordered <- canonicalize_target(df_reordered, fit)
  expect_equal(res_reordered$obs_c_id, c(1L, 2L, 2L))

  # but it must correspond to obs_id one-to-one
  df_disagree <- df_group
  df_disagree$obs_c_id <- c(1L, 1L, 2L)
  expect_error(
    canonicalize_target(df_disagree, fit),
    err_pattern(ERR_TARGET_INVALID_OBS_C_ID)
  )
  df_agree <- df_group
  df_agree$obs_c_id <- c(1L, 2L, 1L)
  expect_equal(canonicalize_target(df_agree, fit)$obs_c_id, c(1L, 1L, 2L))

  # obs_c_id alone also groups rows
  df_c_id <- df_group
  df_c_id$obs_id <- NULL
  df_c_id$obs_c_id <- c(1L, 2L, 1L)
  expect_equal(canonicalize_target(df_c_id, fit)$age, c(3L, 2L, 1L))
})

test_that("canonicalize_target requires observations representable as age groups", {
  fit <- make_mock_fit()
  base <- data.frame(
    loc_id = "schlA",
    age = c(3L, 2L),
    cohort = c(4L, 5L),
    dose = 1L,
    weight = c(0.5, 0.5),
    obs_id = "grp"
  )
  expect_no_error(canonicalize_target(base, fit))

  # a single location and dose
  df_loc <- base
  df_loc$loc_id <- c("schlA", "schlB")
  err_loc <- expect_error(
    canonicalize_target(df_loc, fit),
    err_pattern(ERR_TARGET_OBS_LOC_DOSE, obs_c_id = "1")
  )
  expect_equal(err_loc$fields$obs_c_id, 1L)

  df_dose <- base
  df_dose$dose <- c(1L, 2L)
  expect_error(
    canonicalize_target(df_dose, fit),
    err_pattern(ERR_TARGET_OBS_LOC_DOSE)
  )

  # distinct, contiguous ages
  df_gap <- base
  df_gap$age <- c(4L, 2L)
  df_gap$cohort <- c(3L, 5L)
  expect_error(
    canonicalize_target(df_gap, fit),
    err_pattern(ERR_TARGET_OBS_AGES, obs_c_id = "1")
  )
  df_dupe <- base
  df_dupe$age <- c(2L, 2L)
  expect_error(
    canonicalize_target(df_dupe, fit),
    err_pattern(ERR_TARGET_OBS_AGES)
  )

  # a snapshot in time: cohort + age constant
  df_time <- base
  df_time$cohort <- c(4L, 4L)
  expect_error(
    canonicalize_target(df_time, fit),
    err_pattern(ERR_TARGET_OBS_COHORTS, obs_c_id = "1")
  )
})

test_that("target_observations summarizes observations as age groups", {
  fit <- make_mock_fit()
  target <- canonicalize_target(
    data.frame(
      loc_id = c("schlA", "schlA", "schlA", "schlB"),
      age = c(2L, 3L, 4L, 1L),
      cohort = c(7L, 6L, 5L, 2L),
      dose = c(1L, 1L, 1L, 2L),
      weight = c(0.2, 0.3, 0.5, 1),
      obs_id = c("grp", "grp", "grp", "one")
    ),
    fit
  )
  obs <- target_observations(target)

  expect_equal(
    names(obs),
    c("obs_c_id", "obs_id", "loc_id", "age_min", "age_max", "cohort", "dose")
  )
  expect_equal(obs$obs_c_id, 1:2)
  expect_equal(obs$age_min, c(2L, 1L))
  # half-open: the oldest age plus 1
  expect_equal(obs$age_max, c(5L, 2L))
  # the cohort of the oldest age
  expect_equal(obs$cohort, c(5L, 2L))
  expect_equal(obs$loc_id, c("schlA", "schlB"))
  expect_equal(obs$dose, c(1L, 2L))

  # without obs_id, the column is omitted
  obs_plain <- target_observations(canonicalize_target(
    data.frame(loc_id = "schlA", age = 2L, cohort = 3L, dose = 1L),
    fit
  ))
  expect_equal(
    names(obs_plain),
    c("obs_c_id", "loc_id", "age_min", "age_max", "cohort", "dose")
  )
  expect_equal(obs_plain$age_max - obs_plain$age_min, 1L)
})

test_that("canonicalize_target maps loc_c_id for create_target output and data.frame targets", {
  fit <- make_mock_fit()

  # Test vector branch delegation
  res_vec <- canonicalize_target(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(2L, 3L),
      cohort = c(5L, 6L),
      dose = c(1L, 2L),
      mode = "strict"
    ),
    fit
  )
  expect_s3_class(res_vec, "data.table")
  expect_equal(
    names(res_vec),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight", "loc_c_id")
  )
  expect_equal(res_vec$loc_c_id, c(4, 5))

  # canonicalize_target accepts a plain data.frame directly
  df_loc <- data.frame(
    loc_id = c("schlA", "schlB"),
    age = c(1L, 2L),
    cohort = c(3L, 4L),
    dose = c(1L, 2L)
  )
  res_df <- canonicalize_target(df_loc, fit)
  expect_s3_class(res_df, "data.table")
  expect_equal(
    names(res_df),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight", "loc_c_id")
  )
  expect_equal(res_df$loc_c_id, c(4, 5))
})

test_that("canonicalize_target performs correct bounds checking against fit object", {
  fit <- make_mock_fit()

  # Location bounds mismatch
  bad_loc_target <- create_target(
    location = "unknown_loc",
    age_min = 1L,
    cohort = 1L,
    dose = 1L
  )
  err_loc <- expect_error(
    canonicalize_target(bad_loc_target, fit),
    err_pattern(ERR_TARGET_INVALID_LOCS, invalid_locs = "unknown_loc")
  )
  diag_loc <- eval_err_diagnostic(
    err_loc,
    list(target = bad_loc_target, fit = fit)
  )
  expect_equal(diag_loc$loc_id, "unknown_loc")

  # Dose bounds mismatch
  bad_dose_target <- create_target(
    location = "schlA",
    age_min = 1L,
    cohort = 1L,
    dose = 3L
  )
  err_dose <- expect_error(
    canonicalize_target(bad_dose_target, fit),
    err_pattern(ERR_TARGET_INVALID_DOSE, n_doses = fit$data$n_doses)
  )
  diag_dose <- eval_err_diagnostic(
    err_dose,
    list(target = bad_dose_target, fit = fit)
  )
  expect_equal(diag_dose$dose, 3L)

  # Age bounds mismatch
  bad_age_target <- create_target(
    location = "schlA",
    age_min = 6L,
    cohort = 1L,
    dose = 1L
  )
  err_age <- expect_error(
    canonicalize_target(bad_age_target, fit),
    err_pattern(ERR_TARGET_INVALID_AGE, n_yr = fit$data$n_yr)
  )
  diag_age <- eval_err_diagnostic(
    err_age,
    list(target = bad_age_target, fit = fit)
  )
  expect_equal(diag_age$age, 6L)

  # Cohort bounds mismatch
  bad_cohort_target <- create_target(
    location = "schlA",
    age_min = 1L,
    cohort = 11L,
    dose = 1L
  )
  err_cohort <- expect_error(
    canonicalize_target(bad_cohort_target, fit),
    err_pattern(ERR_TARGET_INVALID_COHORT, n_cohort = fit$data$n_cohort)
  )
  diag_cohort <- eval_err_diagnostic(
    err_cohort,
    list(target = bad_cohort_target, fit = fit)
  )
  expect_equal(diag_cohort$cohort, 11L)
})

test_that("create_target builds a grid with mode='snapshot'", {
  # Successful case
  res <- create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L, 4L),
    cohort = c(5L),
    dose = c(1L, 2L),
    mode = "snapshot"
  )

  expect_s3_class(res, "data.table")
  expect_equal(
    names(res),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight")
  )
  expect_equal(nrow(res), 12)
  expect_equal(res$obs_c_id, 1:12)
  expect_true(all(res$weight == 1.0))

  # Constant sum check: max_age = 4, ref_cohort = 5, sum = 9
  expect_true(all(res$age + res$cohort == 9L))

  # Specific mappings
  expect_equal(unique(res[age == 4L, cohort]), 5L)
  expect_equal(unique(res[age == 3L, cohort]), 6L)
  expect_equal(unique(res[age == 2L, cohort]), 7L)

  # Error when cohort is not a single reference value
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(2L, 3L),
      cohort = c(5L, 6L),
      dose = c(1L, 2L),
      mode = "snapshot"
    ),
    "`cohort` must be a single reference value in 'snapshot' mode"
  )
})

test_that("create_target works with mode='snapshot' and validates output", {
  fit <- make_mock_fit()

  # Successful case
  res <- canonicalize_target(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(2L, 3L, 4L),
      cohort = 5L,
      dose = c(1L, 2L),
      mode = "snapshot"
    ),
    fit
  )
  expect_s3_class(res, "data.table")
  expect_equal(
    names(res),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight", "loc_c_id")
  )
  expect_true(all(res$age + res$cohort == 9L))
  expect_equal(res$loc_c_id, rep(c(4, 5), times = 6))

  # Cohort bounds mismatch via calculated cohort (constant sum exceeds bounds)
  expect_error(
    canonicalize_target(
      create_target(
        location = "schlA",
        age_min = c(1L, 2L, 4L),
        cohort = 8L,
        dose = 1L,
        mode = "snapshot"
      ),
      fit
    ),
    "cohort.*must contain values between 1 and"
  )
})

test_that("create_target output canonicalizes against a fit", {
  fit <- make_mock_fit()
  grp <- suppressMessages(create_target(
    location = "schlA",
    age_min = 1,
    age_max = 4,
    cohort = 5,
    dose = 1
  ))
  res <- canonicalize_target(grp, fit)
  expect_equal(res$obs_c_id, rep(1L, 3L))
  expect_equal(sum(res$weight), 1)
  expect_equal(target_observations(res)$age_max, 4L)
})

test_that("create_target accepts the deprecated age argument with a warning", {
  expect_warning(
    res <- create_target("A", age = 5, cohort = 14, dose = 2),
    err_pattern(MSG_TARGET_AGE_DEPRECATED)
  )
  expect_equal(res$age, 5)
  expect_error(
    create_target("A", age_min = 5, age = 5, cohort = 14, dose = 2),
    err_pattern(ERR_TARGET_AGE_DEPRECATED_BOTH)
  )
})

test_that("create_target expands age ranges into uniformly weighted single-year points", {
  expect_message(
    res <- create_target(
      location = "schlA",
      age_min = 5,
      age_max = 11,
      cohort = 14,
      dose = 2
    ),
    err_pattern(MSG_TARGET_UNIFORM_WEIGHTS, n_obs = 1),
    class = "imugap_message"
  )

  expect_equal(
    names(res),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight")
  )
  # one observation, the single-year ages 5 to 10
  expect_equal(res$obs_c_id, rep(1L, 6L))
  expect_equal(res$age, 5:10)
  expect_equal(res$weight, rep(1 / 6, 6L))
  # `cohort` is that of the oldest age; younger ages have later cohorts
  expect_equal(res[age == 10L, cohort], 14L)
  expect_true(all(res$age + res$cohort == 24L))

  # several ranges are separate observations
  res_multi <- suppressMessages(create_target(
    location = c("schlA", "schlB"),
    age_min = c(2, 5),
    age_max = c(3, 11),
    cohort = 14,
    dose = 1,
    mode = "enumerate"
  ))
  expect_equal(length(unique(res_multi$obs_c_id)), 4L)
  expect_equal(res_multi[, sum(weight), by = obs_c_id]$V1, rep(1, 4L))
  expect_equal(res_multi[, .N, by = obs_c_id]$N, c(1L, 1L, 6L, 6L))

  # no message when every range is a single year
  expect_no_message(create_target(
    "schlA",
    age_min = 2:4,
    cohort = 1,
    dose = 1,
    mode = "enumerate"
  ))
})

test_that("create_target scales end-point weights by the width a fractional bound covers", {
  res <- suppressMessages(create_target(
    location = "schlA",
    age_min = 4.5,
    age_max = 18.5,
    cohort = 5,
    dose = 1
  ))
  # points 5 through 18, with half weight at both ends (0.5 of a year covered each)
  expect_equal(res$age, 5:18)
  expect_equal(res$weight, c(0.5, rep(1, 12L), 0.5) / 13)

  # only the fractional bound is scaled
  res_w <- suppressMessages(create_target("schlA", 4.2, 5, 1, age_max = 18.3))
  expect_equal(res_w$age, 5:18)
  expect_equal(res_w$weight, c(0.8, rep(1, 12L), 0.3) / 13.1)

  # a range inside one point-to-point span: a single point has weight 1
  res_one <- create_target("schlA", 4.2, 5, 1, age_max = 5.6)
  expect_equal(res_one$weight, 1)

  res_hi <- suppressMessages(create_target("schlA", 5, 5, 1, age_max = 8.5))
  expect_equal(res_hi$age, 5:8)
  expect_equal(res_hi$weight, c(1, 1, 1, 0.5) / 3.5)

  # an age range is half-open: points are the whole ages in [age_min, age_max)
  res_ho <- suppressMessages(create_target("schlA", 0, 5, 1, age_max = 5))
  expect_equal(res_ho$age, 0:4)
})

test_that("create_target snapshot mode anchors age ranges on the oldest age", {
  res <- suppressMessages(create_target(
    location = "schlA",
    age_min = c(5, 11),
    age_max = c(11, 19),
    cohort = 10,
    dose = 2,
    mode = "snapshot"
  ))
  # one snapshot in time: the oldest age (18) has the reference cohort
  expect_true(all(res$age + res$cohort == 28L))
  expect_equal(res[age == 18L, cohort], 10L)
  expect_equal(res[age == 10L, cohort], 18L)
  expect_equal(res[, .N, by = obs_c_id]$N, c(6L, 8L))

  # single-year ranges reproduce plain snapshot cohorts
  res_single <- create_target(
    "schlA",
    age_min = 2:4,
    cohort = 5,
    dose = 1,
    mode = "snapshot"
  )
  expect_equal(res_single$cohort, c(7L, 6L, 5L))
})

test_that("create_target error mode reuses length-1 arguments with one message", {
  expect_message(
    res <- create_target(
      location = c("schlA", "schlB", "schlC"),
      age_min = 5,
      cohort = c(16, 15, 14),
      dose = 2
    ),
    err_pattern(
      MSG_TARGET_REUSED_ARGS,
      args = "age_min, age_max, dose",
      n_rows = 3
    ),
    class = "imugap_message"
  )
  expect_equal(res$age, rep(5L, 3L))
  expect_equal(res$dose, rep(2, 3L))

  # nothing to extend: no message
  expect_no_message(create_target("schlA", age_min = 5, cohort = 14, dose = 2))
  expect_no_message(create_target(
    location = c("schlA", "schlB"),
    age_min = c(5, 6),
    cohort = c(14, 13),
    dose = c(1, 2)
  ))
})

test_that("create_target takes weights as a list with one vector per age range", {
  w <- list(c(5, 4, 3, 2, 1), c(3, 2, 1))
  expect_message(
    res <- create_target(
      location = c("schlA", "schlB"),
      age_min = c(0, 5),
      age_max = c(5, 8),
      cohort = 14,
      dose = 2,
      mode = "enumerate",
      weight = w
    ),
    err_pattern(MSG_TARGET_WEIGHTS_NORMALIZED, n_obs = 4),
    class = "imugap_message"
  )
  expect_equal(res[obs_c_id == 1L, weight], w[[1L]] / 15)
  expect_equal(res[obs_c_id == 4L, weight], w[[2L]] / 6)
  expect_equal(res[, sum(weight), by = obs_c_id]$V1, rep(1, 4L))

  # weights that already sum to 1 are not announced
  expect_no_message(create_target(
    "schlA",
    age_min = 0,
    age_max = 2,
    cohort = 4,
    dose = 1,
    weight = list(c(0.25, 0.75))
  ))

  # fractional ends scale the supplied weight of the end points by the width covered
  frac <- create_target(
    "schlA",
    age_min = 4.5,
    age_max = 7,
    cohort = 4,
    dose = 1,
    weight = list(c(1, 1))
  ) |>
    suppressMessages()
  expect_equal(frac$weight, c(0.5, 1) / 1.5)

  # 'strict' mode: one element per observation; 'recycle': recycling exactly
  err <- suppressMessages(create_target(
    location = c("schlA", "schlB"),
    age_min = c(0, 5),
    age_max = c(2, 7),
    cohort = c(14, 14),
    dose = 2,
    weight = list(c(1, 3), c(1, 1))
  ))
  expect_equal(err$weight, c(0.25, 0.75, 0.5, 0.5))
  rec <- suppressMessages(create_target(
    location = c("schlA", "schlB", "schlC", "schlD"),
    age_min = 0,
    age_max = 2,
    cohort = 14,
    dose = 2,
    mode = "recycle",
    weight = list(c(1, 3), c(1, 1))
  ))
  expect_equal(rec$weight, c(0.25, 0.75, 0.5, 0.5, 0.25, 0.75, 0.5, 0.5))
})

test_that("create_target takes weights as a function of age", {
  res <- create_target(
    location = "schlA",
    age_min = c(5, 11),
    age_max = c(8, 13),
    cohort = 14,
    dose = 2,
    mode = "enumerate",
    weight = function(age) age - 3
  ) |>
    expect_silent()
  first <- res[obs_c_id == 1L]
  expect_equal(first$weight, (first$age - 3) / sum(first$age - 3))
  expect_equal(res[, sum(weight), by = obs_c_id]$V1, rep(1, 2L))
})

test_that("create_target validates age ranges and weights", {
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      age_max = c(6, 7),
      cohort = 1,
      dose = 1
    ),
    err_pattern(ERR_HELP_AGE_MAX_LEN, n_age_min = 1, n_age_max = 2)
  )
  expect_error(
    create_target(
      "schlA",
      age_min = c(5, 8),
      age_max = c(6, 8),
      cohort = 1,
      dose = 1,
      mode = "enumerate"
    ),
    err_pattern(ERR_TARGET_AGE_RANGE, rows = 2)
  )
  expect_error(
    create_target("schlA", age_min = 4.2, age_max = 4.8, cohort = 1, dose = 1),
    err_pattern(ERR_TARGET_RANGE_EMPTY, rows = 1)
  )

  # lists: one entry per observation, one positive finite number per whole age
  base_args <- list("schlA", age_min = 0, age_max = 2, cohort = 1, dose = 1)
  expect_error(
    do.call(create_target, c(base_args, list(weight = c(1, 1)))),
    err_pattern(ERR_TARGET_WEIGHT_LIST, mode = "strict", n_entries = 1)
  )
  expect_error(
    do.call(create_target, c(base_args, list(weight = list(c(1, 1), c(1, 1))))),
    err_pattern(ERR_TARGET_WEIGHT_LIST, mode = "strict")
  )
  expect_error(
    do.call(create_target, c(base_args, list(weight = list(c(1, 1, 1))))),
    err_pattern(ERR_TARGET_WEIGHT_POINTS, entries = 1)
  )
  expect_error(
    do.call(create_target, c(base_args, list(weight = list(c(1, -1))))),
    err_pattern(ERR_TARGET_WEIGHT_POINTS, entries = 1)
  )
  expect_error(
    create_target(
      c("schlA", "schlB"),
      age_min = c(0, 0),
      age_max = c(2, 2),
      cohort = 1,
      dose = 1,
      mode = "recycle",
      weight = list(c(1, 1), c(1, 1), c(1, 1))
    ),
    err_pattern(ERR_TARGET_WEIGHT_LIST, mode = "recycle")
  )
  expect_error(
    do.call(create_target, c(base_args, list(weight = function(age) -age))),
    err_pattern(ERR_TARGET_AGE_WEIGHT)
  )
  expect_error(
    do.call(create_target, c(base_args, list(weight = function(age) 1))),
    err_pattern(ERR_TARGET_AGE_WEIGHT)
  )
})

test_that("create_target recycle mode announces the arguments it extends", {
  expect_message(
    res <- create_target(
      location = c("schlA", "schlB", "schlC", "schlD"),
      age_min = c(5, 6),
      cohort = 14,
      dose = c(1, 2, 3, 4),
      mode = "recycle"
    ),
    err_pattern(
      MSG_TARGET_RECYCLED_ARGS,
      args = "age_min, age_max, cohort",
      n_rows = 4
    ),
    class = "imugap_message"
  )
  expect_equal(res$age, c(5, 6, 5, 6))

  # a weight list shorter than the observations is extended too
  expect_message(
    suppressWarnings(create_target(
      location = c("schlA", "schlB"),
      age_min = 0,
      age_max = 2,
      cohort = 1,
      dose = 1,
      mode = "recycle",
      weight = list(c(0.5, 0.5))
    )),
    err_pattern(
      MSG_TARGET_RECYCLED_ARGS,
      args = "age_min, age_max, cohort, dose, weight"
    ),
    class = "imugap_message"
  )

  # nothing extended: no message
  expect_no_message(create_target(
    location = c("schlA", "schlB"),
    age_min = c(5, 6),
    cohort = c(14, 13),
    dose = c(1, 2),
    mode = "recycle"
  ))
})

test_that("create_target accepts the deprecated 'error' mode with a warning", {
  expect_warning(
    res <- create_target(
      "A",
      age_min = 5,
      cohort = 14,
      dose = 2,
      mode = "error"
    ),
    err_pattern(MSG_TARGET_MODE_DEPRECATED)
  )
  expect_equal(res$age, 5)
})

test_that("canonicalize_target keeps any obs_c_id numbering that matches obs_id one-to-one", {
  fit <- make_mock_fit()
  rows <- data.table::data.table(
    loc_id = "schlA",
    age = c(1L, 2L, 1L),
    cohort = c(5L, 4L, 5L),
    dose = 1L,
    obs_id = c("b", "b", "a"),
    weight = c(0.5, 0.5, 1),
    obs_c_id = c(2L, 2L, 1L)
  )
  res <- canonicalize_target(rows, fit)
  expect_equal(res$obs_c_id, c(1L, 2L, 2L))
  expect_equal(res$obs_id, c("a", "b", "b"))
  # re-sorting canonical output leaves it valid, and the input is not modified
  expect_equal(canonicalize_target(res[3:1], fit)$obs_c_id, c(1L, 2L, 2L))
  expect_equal(rows$obs_c_id, c(2L, 2L, 1L))

  # not one-to-one, in either direction
  for (bad in list(c(1L, 2L, 2L), c(1L, 1L, 1L))) {
    wrong <- data.table::copy(rows)[, obs_c_id := bad]
    expect_error(
      canonicalize_target(wrong, fit),
      err_pattern(ERR_TARGET_INVALID_OBS_C_ID)
    )
  }
})

test_that("canonicalize_target rejects non-integer age, cohort, and dose", {
  fit <- make_mock_fit()
  good <- data.table::data.table(
    loc_id = "schlA",
    age = 1,
    cohort = 5,
    dose = 1
  )
  expect_type(canonicalize_target(good, fit)$age, "integer")
  for (col in c("age", "cohort", "dose")) {
    bad <- data.table::copy(good)
    data.table::set(bad, j = col, value = 1.5)
    expect_error(
      canonicalize_target(bad, fit),
      err_pattern(ERR_MUST_BE_INTEGER, name = "target", col = col)
    )
  }
})

test_that("canonicalize_target weights the rows of an observation uniformly by default", {
  fit <- make_mock_fit()
  rows <- data.table::data.table(
    loc_id = "schlA",
    age = c(1L, 2L, 3L, 1L),
    cohort = c(5L, 4L, 3L, 5L),
    dose = 1L,
    obs_id = c("a", "a", "a", "b")
  )
  expect_message(
    res <- canonicalize_target(rows, fit),
    err_pattern(MSG_TARGET_UNIFORM_WEIGHTS, n_obs = 1),
    class = "imugap_message"
  )
  expect_equal(res$weight, c(rep(1 / 3, 3L), 1))

  # one row per observation: weight 1, silently
  expect_no_message(res_single <- canonicalize_target(rows[, !"obs_id"], fit))
  expect_equal(res_single$weight, rep(1, 4L))

  # supplied weights are not rescaled
  expect_error(
    canonicalize_target(data.table::copy(rows)[, weight := 1], fit),
    err_pattern(ERR_WEIGHT_SUM, groups = "1")
  )
})

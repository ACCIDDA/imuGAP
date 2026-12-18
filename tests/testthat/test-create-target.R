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

test_that("create_target builds a grid with mode='error'", {
  # Successful case
  res <- create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L),
    cohort = c(5L, 6L),
    dose = c(1L, 2L),
    mode = "error"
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
      age_min = c(2L),
      cohort = c(5L, 6L),
      dose = c(1L, 2L),
      mode = "error"
    ),
    "all arguments must have the same length"
  )

  # Zero length cases
  expect_error(
    create_target(
      location = character(0),
      age_min = c(2L),
      cohort = c(5L),
      dose = c(1L),
      mode = "error"
    ),
    "arguments cannot have length zero; the following do: location"
  )

  expect_error(
    create_target(
      location = character(0),
      age_min = integer(0),
      cohort = c(5L),
      dose = c(1L),
      mode = "error"
    ),
    "arguments cannot have length zero; the following do: location, age_min"
  )

  # Missing arguments case
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      mode = "error"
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
      mode = "error"
    ),
    "arguments cannot contain NA values; the following do: location"
  )

  expect_error(
    create_target(
      location = c("schlA"),
      age_min = c(NA_integer_),
      cohort = c(NA_integer_),
      dose = c(1L),
      mode = "error"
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
  res <- create_target(
    location = c("schlA", "schlB"),
    age_min = c(2L, 3L, 4L),
    cohort = c(5L),
    dose = c(1L, 2L),
    mode = "recycle"
  )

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
    err_pattern(ERR_TARGET_INVALID_OBS_C_ID)
  )

  # weights must be in (0, 1], without NAs
  df_bad_wt <- df_custom
  df_bad_wt$weight <- c(1, -2)
  expect_error(
    canonicalize_target(df_bad_wt, fit),
    err_pattern(ERR_TARGET_INVALID_WEIGHT)
  )

  df_na_wt <- df_custom
  df_na_wt$weight <- c(1, NA_real_)
  expect_error(
    canonicalize_target(df_na_wt, fit),
    err_pattern(ERR_TARGET_INVALID_WEIGHT)
  )

  df_big_wt <- df_custom
  df_big_wt$weight <- c(1, 2)
  expect_error(
    canonicalize_target(df_big_wt, fit),
    err_pattern(ERR_TARGET_INVALID_WEIGHT)
  )

  # an observation's weights must sum to 1
  df_short_wt <- df_custom
  df_short_wt$weight <- c(0.5, 1)
  err_sum <- expect_error(
    canonicalize_target(df_short_wt, fit),
    err_pattern(ERR_TARGET_WEIGHT_SUM, obs_c_id = "1")
  )
  expect_equal(err_sum$fields$obs_c_id, 1L)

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

  # obs_c_id given alongside obs_id must agree with it
  df_disagree <- df_group
  df_disagree$obs_c_id <- c(2L, 1L, 2L)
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
      mode = "error"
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

test_that("create_target expands age groups into equally weighted single-year populations", {
  expect_message(
    res <- create_target(
      location = "schlA",
      age_min = 5,
      age_max = 11,
      cohort = 14,
      dose = 2
    ),
    err_pattern(MSG_TARGET_EQUAL_AGE_WEIGHTS, n_groups = 1),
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

  # a partially covered age at the end of the range is weighted by its coverage
  res_part <- suppressMessages(create_target(
    location = "schlA",
    age_min = 17,
    age_max = 18.5,
    cohort = 5,
    dose = 1
  ))
  expect_equal(res_part$age, 17:18)
  expect_equal(res_part$weight, c(2 / 3, 1 / 3))

  # several groups are separate observations, and a one-year range is not a group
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

test_that("create_target snapshot mode anchors age groups on the oldest age", {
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

test_that("create_target accepts explicit obs_id and weight", {
  # 'recycle' mode: single values and exactly recycling vectors
  res <- create_target(
    location = "schlA",
    age_min = 5:7,
    cohort = c(16, 15, 14),
    dose = 2,
    mode = "recycle",
    obs_id = "ages 5-7",
    weight = c(0.5, 0.3, 0.2)
  )
  expect_equal(res$obs_c_id, rep(1L, 3L))
  expect_equal(res$obs_id, rep("ages 5-7", 3L))
  expect_equal(res$weight, c(0.5, 0.3, 0.2))
  expect_equal(
    names(res),
    c("obs_c_id", "loc_id", "age", "cohort", "dose", "weight", "obs_id")
  )

  # observations are numbered by first appearance and rows grouped by observation
  res_two <- create_target(
    location = c("schlA", "schlB", "schlA"),
    age_min = c(5, 6, 7),
    cohort = c(16, 15, 14),
    dose = c(2, 2, 2),
    mode = "error",
    obs_id = c("b", "a", "b"),
    weight = c(0.5, 1, 0.5)
  )
  expect_equal(res_two$obs_id, c("b", "b", "a"))
  expect_equal(res_two$obs_c_id, c(1L, 1L, 2L))
  expect_equal(res_two$age, c(5, 7, 6))

  # 'recycle' mode: must recycle exactly across the rows
  res_rec <- create_target(
    location = "schlA",
    age_min = c(5, 6, 7, 8),
    cohort = c(16, 15, 14, 13),
    dose = 2,
    mode = "recycle",
    obs_id = c("x", "y"),
    weight = 0.5
  )
  expect_equal(res_rec$obs_c_id, c(1L, 1L, 2L, 2L))
  expect_equal(res_rec$age, c(5, 7, 6, 8))
  expect_error(
    create_target(
      location = "schlA",
      age_min = c(5, 6, 7, 8),
      cohort = 16,
      dose = 2,
      mode = "recycle",
      weight = c(0.5, 0.25, 0.25)
    ),
    err_pattern(ERR_TARGET_WEIGHT_LEN, mode = "recycle", args = "weight")
  )

  # a vector must recycle exactly, or in 'error' mode match the others
  expect_error(
    create_target(
      location = c("schlA", "schlB", "schlA"),
      age_min = c(5, 6, 7),
      cohort = c(16, 15, 14),
      dose = c(2, 2, 2),
      mode = "error",
      weight = c(0.5, 0.5)
    ),
    err_pattern(ERR_TARGET_WEIGHT_LEN, mode = "error", args = "weight")
  )
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(5, 6),
      cohort = c(16, 15),
      dose = 2,
      mode = "recycle",
      obs_id = c("a", "b", "c")
    ),
    err_pattern(ERR_TARGET_WEIGHT_LEN, args = "obs_id")
  )

  # grids of combinations take neither
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(5, 6),
      cohort = 16,
      dose = 2,
      mode = "enumerate",
      weight = c(0.5, 0.5)
    ),
    err_pattern(ERR_TARGET_GRID_WEIGHTS, mode = "enumerate", args = "weight")
  )
})

test_that("create_target validates age ranges and observation labels", {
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
      mode = "recycle"
    ),
    err_pattern(ERR_TARGET_AGE_RANGE, rows = 2)
  )
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      age_max = 11,
      cohort = 14,
      dose = 2,
      weight = 0.5
    ),
    err_pattern(ERR_TARGET_GROUP_WITH_WEIGHTS)
  )
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      age_max = 11,
      cohort = 14,
      dose = 2,
      obs_id = "a"
    ),
    err_pattern(ERR_TARGET_GROUP_WITH_WEIGHTS)
  )
  expect_error(
    create_target(
      location = c("schlA", "schlB"),
      age_min = c(5, 6),
      cohort = c(16, 15),
      dose = 2,
      obs_id = c("a", NA)
    ),
    err_pattern(ERR_TARGET_OBS_ID_PARTIAL)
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

test_that("create_target weights ages within age groups by a function or a named vector", {
  by_name <- c("5" = 50, "6" = 30, "7" = 20)
  named <- create_target(
    "schlA",
    age_min = 5,
    age_max = 8,
    cohort = 14,
    dose = 2,
    weight = by_name
  ) |>
    expect_silent()
  expect_equal(named$age, 5:7)
  expect_equal(named$weight, unname(by_name) / sum(by_name))

  by_fn <- create_target(
    "schlA",
    age_min = 5,
    age_max = 8,
    cohort = 14,
    dose = 2,
    weight = function(age) c(50, 30, 20)[age - 4]
  )
  expect_equal(by_fn$weight, named$weight)

  # relative weights apply to every group, normalized within each; partial years scale
  groups <- create_target(
    c("schlA", "schlB"),
    age_min = c(5, 5),
    age_max = c(7, 8),
    cohort = 14,
    dose = 2,
    mode = "enumerate",
    weight = function(age) age - 3
  )
  sums <- groups[, list(total = sum(weight)), by = obs_c_id]
  expect_equal(sums$total, rep(1, nrow(sums)))
  first <- groups[obs_c_id == 1L]
  expect_equal(first$weight, (first$age - 3) / sum(first$age - 3))

  frac <- create_target(
    "schlA",
    age_min = 5,
    age_max = 7.5,
    cohort = 14,
    dose = 2,
    weight = function(age) rep(1, length(age))
  )
  expect_equal(frac$weight, c(1, 1, 0.5) / 2.5)
})

test_that("create_target validates weights by age", {
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      age_max = 8,
      cohort = 14,
      dose = 2,
      weight = c("5" = 1, "6" = 1)
    ),
    err_pattern(ERR_TARGET_AGE_WEIGHT, ages = "7")
  )
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      age_max = 7,
      cohort = 14,
      dose = 2,
      weight = function(age) c(1, -1)
    ),
    err_pattern(ERR_TARGET_AGE_WEIGHT, ages = "6")
  )
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      age_max = 7,
      cohort = 14,
      dose = 2,
      weight = function(age) 1
    ),
    err_pattern(ERR_TARGET_AGE_WEIGHT)
  )
  expect_error(
    create_target(
      "schlA",
      age_min = 5,
      cohort = 14,
      dose = 2,
      weight = function(age) 1
    ),
    err_pattern(ERR_TARGET_AGE_WEIGHT_NO_GROUP)
  )
})

test_that("create_target rejects explicit obs_id or weight in grid modes", {
  for (m in c("enumerate", "snapshot")) {
    expect_error(
      create_target(
        "A",
        age_min = 5:7,
        cohort = 14,
        dose = 2,
        mode = m,
        obs_id = "g"
      ),
      err_pattern(ERR_TARGET_GRID_WEIGHTS, mode = m, args = "obs_id")
    )
    expect_error(
      create_target(
        "A",
        age_min = 5:7,
        cohort = 14,
        dose = 2,
        mode = m,
        weight = 1
      ),
      err_pattern(ERR_TARGET_GRID_WEIGHTS, mode = m, args = "weight")
    )
  }
})

test_that("create_target treats a unit weight with age groups as no weights", {
  res <- create_target(
    "A",
    age_min = 5,
    age_max = 8,
    cohort = 14,
    dose = 2,
    weight = 1
  ) |>
    suppressMessages()
  expect_equal(res$weight, rep(1 / 3, 3))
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

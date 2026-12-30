# Fit checks (#158). Backend diagnostics are built by hand in the shape
# flexstanr::backend_diagnostics() returns, so no Stan fit is needed.

fake_diag <- function(
  rhat = c(1.001, 1.002),
  ess_bulk = c(900, 1200),
  ess_tail = c(800, 1000),
  num_divergent = c(0L, 0L),
  num_max_treedepth = c(0L, 0L),
  ebfmi = c(0.9, 1.1)
) {
  n_chains <- length(num_divergent)
  list(
    parameters = data.frame(variable = c("a", "b"), rhat, ess_bulk, ess_tail),
    chains = data.frame(
      chain = seq_len(n_chains),
      num_divergent,
      num_max_treedepth,
      ebfmi
    ),
    n_chains = n_chains,
    n_iter = 500L,
    max_treedepth = 10L
  )
}

failed_checks <- function(d) d$checks$check[d$checks$ok %in% FALSE]

# Run sampling() with rstan and backend_diagnostics() mocked; return the fit
# and every warning signaled, muffled.
sample_with_diag <- function(diag_fun) {
  warnings <- list()
  fit <- withCallingHandlers(
    with_mocked_bindings(
      with_mocked_bindings(
        imuGAP::sampling(
          observations = data.frame(
            obs_id = c("o1", "o2"),
            positive = c(5L, 10L),
            sample_n = c(10L, 20L)
          ),
          populations = data.frame(
            obs_id = c("o1", "o2"),
            loc_id = "state",
            cohort = 1L,
            age = 5L,
            dose = 1:2
          ),
          locations = data.frame(loc_id = "state", parent_id = NA)
        ),
        sampling = function(...) structure(list(), class = "stanfit_mock"),
        .package = "rstan"
      ),
      backend_diagnostics = diag_fun,
      .package = "flexstanr"
    ),
    warning = function(w) {
      warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  list(fit = fit, warnings = warnings)
}

test_that("checks apply the Stan guidance thresholds", {
  cases <- list(
    list(args = list(), failed = character()),
    list(args = list(rhat = c(1.001, 1.01)), failed = "rhat"),
    list(args = list(ess_bulk = c(199, 900)), failed = "ess_bulk"),
    list(args = list(ess_tail = c(199, 900)), failed = "ess_tail"),
    list(args = list(num_divergent = c(0L, 3L)), failed = "divergences"),
    # ESS needs 100 per chain, so 150 passes with one chain
    list(
      args = list(
        ess_bulk = c(150, 900),
        num_divergent = 0L,
        num_max_treedepth = 0L,
        ebfmi = 1
      ),
      failed = character()
    )
  )
  for (case in cases) {
    d <- new_fit_diagnostics(do.call(fake_diag, case$args))
    expect_s3_class(d, "imugap_diagnostics")
    expect_equal(failed_checks(d), case$failed)
    expect_equal(d$ok, length(case$failed) == 0L)
  }
})

test_that("E-BFMI and tree depth are reported without failing the fit", {
  d <- new_fit_diagnostics(fake_diag(
    ebfmi = c(0.1, 0.9),
    num_max_treedepth = c(4L, 0L)
  ))
  expect_true(d$ok)
  expect_equal(failed_checks(d), c("ebfmi", "treedepth"))
  expect_equal(d$checks$value[5:6], c(1, 4))
})

test_that("values that cannot be computed are NA, not failures", {
  d <- new_fit_diagnostics(fake_diag(rhat = c(NA, NA), ebfmi = c(NA, NA)))
  expect_true(is.na(d$checks$ok[d$checks$check == "rhat"]))
  expect_true(is.na(d$checks$ok[d$checks$check == "ebfmi"]))
  expect_true(d$ok)

  partial <- new_fit_diagnostics(fake_diag(rhat = c(NA, 1.5)))
  expect_equal(partial$checks$value[1L], 1.5)
  expect_false(partial$ok)
})

test_that("an unreliable fit signals a classed warning with the failing checks", {
  bad <- new_fit_diagnostics(fake_diag(
    rhat = c(1.2, 1),
    num_divergent = c(2L, 0L),
    ebfmi = c(0.1, 0.9)
  ))
  w <- expect_warning(
    warn_if_unreliable(bad),
    class = "imugap_convergence_warning"
  )
  expect_s3_class(w, "imugap_warning")
  expect_equal(w$checks$check, c("rhat", "divergences"))
  expect_identical(w$diagnostics, bad)
  msg <- conditionMessage(w)
  expect_match(
    msg,
    "Largest R-hat is 1.2000 (should be below 1.01)",
    fixed = TRUE
  )
  expect_match(msg, "Divergent transitions is 2 (should be 0)", fixed = TRUE)
  expect_match(msg, "adapt_delta", fixed = TRUE)

  expect_no_warning(warn_if_unreliable(new_fit_diagnostics(fake_diag())))
})

test_that("sampling() stores the checks and warns only when they fail", {
  good <- sample_with_diag(function(...) fake_diag())
  expect_true(good$fit$diagnostics$ok)
  classes <- unlist(lapply(good$warnings, class))
  expect_false("imugap_convergence_warning" %in% classes)

  bad <- sample_with_diag(function(...) fake_diag(rhat = c(1.3, 1)))
  expect_s3_class(bad$fit, "imugap_fit")
  expect_false(bad$fit$diagnostics$ok)
  classes <- unlist(lapply(bad$warnings, class))
  expect_true("imugap_convergence_warning" %in% classes)

  # A failure to compute the checks keeps the fit.
  broken <- sample_with_diag(function(...) stop("no sampler parameters"))
  expect_s3_class(broken$fit, "imugap_fit")
  expect_null(broken$fit$diagnostics)
  failed <- Filter(
    function(w) inherits(w, "imugap_diagnostics_failed"),
    broken$warnings
  )
  expect_length(failed, 1L)
  expect_match(conditionMessage(failed[[1L]]), "no sampler parameters")
})

test_that("check_fit() returns stored checks and computes missing ones", {
  stored <- new_fit_diagnostics(fake_diag())
  fit <- structure(list(diagnostics = stored), class = "imugap_fit")
  expect_identical(check_fit(fit), stored)

  # A fit saved before diagnostics existed has none stored.
  old_fit <- structure(list(raw_fit = "raw"), class = "imugap_fit")
  computed <- with_mocked_bindings(
    check_fit(old_fit),
    backend_diagnostics = function(raw_fit) {
      fake_diag(num_divergent = c(1L, 0L))
    },
    .package = "flexstanr"
  )
  expect_false(computed$ok)

  expect_error(check_fit(list()), err_pattern(ERR_NOT_IMUGAP_FIT, name = "fit"))
})

test_that("printing reports each check and a verdict", {
  good <- new_fit_diagnostics(fake_diag())
  expect_output(print(good), "2 chain(s), 500 post-warmup", fixed = TRUE)
  expect_output(print(good), "[ OK ] Largest R-hat: 1.0020", fixed = TRUE)
  expect_output(print(good), "passed the convergence checks")
  expect_invisible(print(good))

  bad <- new_fit_diagnostics(fake_diag(
    rhat = c(NA, NA),
    ess_bulk = c(50, 900),
    num_max_treedepth = c(3L, 0L)
  ))
  out <- capture.output(print(bad))
  expect_true(
    "  [FAIL] Smallest bulk ESS: 50 (should be at least 200)" %in% out
  )
  expect_true(
    "  [NOTE] Transitions at max tree depth: 3 (should be 0)" %in% out
  )
  expect_true(
    "  [ -- ] Largest R-hat: not available (should be below 1.01)" %in% out
  )
  expect_match(out[length(out)], "estimates may be unreliable")
})

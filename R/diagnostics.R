# Fit checks (#158). flexstanr::backend_diagnostics() reads the numbers from
# either backend; imuGAP sets the thresholds and the wording. Thresholds follow
# the Stan guidance (Vehtari et al. 2021). R-hat, ESS and divergences decide
# whether a fit is reliable; E-BFMI and tree depth are reported for information.

fit_check_labels <- c(
  rhat = "Largest R-hat",
  ess_bulk = "Smallest bulk ESS",
  ess_tail = "Smallest tail ESS",
  divergences = "Divergent transitions",
  ebfmi = "Chains with E-BFMI below 0.3",
  treedepth = "Transitions at max tree depth"
)

# Summarize flexstanr::backend_diagnostics() output as `imugap_diagnostics`.
new_fit_diagnostics <- function(diag) {
  agg <- function(x, f) if (all(is.na(x))) NA_real_ else f(x, na.rm = TRUE)
  pars <- diag$parameters
  chains <- diag$chains
  value <- c(
    agg(pars$rhat, max),
    agg(pars$ess_bulk, min),
    agg(pars$ess_tail, min),
    agg(chains$num_divergent, sum),
    agg(chains$ebfmi < 0.3, sum),
    agg(chains$num_max_treedepth, sum)
  )
  ess_min <- 100 * diag$n_chains
  ess_target <- paste("at least", ess_min)
  checks <- data.frame(
    check = names(fit_check_labels),
    label = unname(fit_check_labels),
    value = value,
    target = c("below 1.01", ess_target, ess_target, "0", "0", "0"),
    required = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
    ok = c(value[1L] < 1.01, value[2:3] >= ess_min, value[4:6] == 0)
  )
  structure(
    c(
      list(ok = !any(checks$ok[checks$required] %in% FALSE), checks = checks),
      diag[c("parameters", "chains", "n_chains", "n_iter", "max_treedepth")]
    ),
    class = "imugap_diagnostics"
  )
}

diagnose_fit <- function(raw_fit) {
  new_fit_diagnostics(flexstanr::backend_diagnostics(raw_fit))
}

# Signal an `imugap_warning` with an extra class that callers can catch.
warn_fit <- function(class, id, message, fields) {
  cond <- imugap_condition("warning", message, id, fields)
  class(cond) <- c(class, class(cond))
  warning(cond)
}

warn_if_unreliable <- function(diagnostics) {
  checks <- diagnostics$checks
  failed <- checks[checks$required & checks$ok %in% FALSE, ]
  if (nrow(failed) > 0L) {
    problems <- sprintf(
      "%s is %s (should be %s)",
      failed$label,
      format_fit_value(failed$value, failed$check),
      failed$target
    )
    message <- format_message(
      MSG_FIT_UNRELIABLE,
      problems = paste(problems, collapse = "; "),
      advice = fit_check_advice(failed$check),
      width = 10000L
    )
    fields <- list(checks = failed, diagnostics = diagnostics)
    warn_fit(
      "imugap_convergence_warning",
      "MSG_FIT_UNRELIABLE",
      message,
      fields
    )
  }
  invisible(diagnostics)
}

# R-hat to four decimals, other values as whole numbers.
format_fit_value <- function(value, check) {
  out <- ifelse(check == "rhat", sprintf("%.4f", value), sprintf("%.0f", value))
  out[is.na(value)] <- "not available"
  out
}

fit_check_advice <- function(failed) {
  paste(
    c(
      if (any(failed %in% c("rhat", "ess_bulk", "ess_tail"))) {
        "Run more iterations (`iter` in stan_options()) and fit again."
      },
      if ("divergences" %in% failed) {
        paste(
          "Divergent transitions can bias estimates and more iterations do not",
          "remove them; try a higher `adapt_delta` and review the model and data."
        )
      }
    ),
    collapse = " "
  )
}

#' @title Check whether a fit can be trusted
#'
#' @description
#' Reports the standard Stan convergence checks for a fit from [sampling()]
#' with a plain-language verdict: a quick first check before the visual
#' inspection in `vignette("examining_fits")`. A fit is reliable when the
#' largest R-hat is below 1.01, the smallest bulk and tail effective sample
#' sizes (ESS) are at least 100 per chain, and there are no divergent
#' transitions (Vehtari et al. 2021). Chains with E-BFMI below 0.3 and
#' transitions at the maximum tree depth are reported for information.
#'
#' [sampling()] stores these checks as `fit$diagnostics` and signals a warning
#' of class `imugap_convergence_warning` when a required check fails. The
#' warning carries the failing checks as `checks`; catch it with
#' [withCallingHandlers()] to keep the fit.
#'
#' @param fit an object of class `imugap_fit` returned by [sampling()].
#'
#' @return an object of class `imugap_diagnostics`: a list with `ok`, a
#'   `checks` data frame (`check`, `label`, `value`, `target`, `required`,
#'   `ok`), and the `parameters`, `chains`, `n_chains`, `n_iter`, and
#'   `max_treedepth` elements of [flexstanr::backend_diagnostics()].
#'
#' @references Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., and
#'   Bürkner, P.-C. (2021). Rank-normalization, folding, and localization: An
#'   improved R-hat for assessing convergence of MCMC. *Bayesian Analysis*,
#'   16(2), 667-718.
#'
#' @examples
#' data("fit_sim", package = "imuGAP")
#' check_fit(fit_sim)
#'
#' @importFrom posterior summarise_draws
#' @export
check_fit <- function(fit) {
  stop_fmt_if(!inherits(fit, "imugap_fit"), ERR_NOT_IMUGAP_FIT, name = "fit")
  if (inherits(fit$diagnostics, "imugap_diagnostics")) {
    fit$diagnostics
  } else {
    diagnose_fit(fit$raw_fit)
  }
}

#' @title Print fit checks
#' @param x an object of class `imugap_diagnostics` returned by [check_fit()].
#' @param ... unused.
#' @return invisibly returns `x`.
#' @export
print.imugap_diagnostics <- function(x, ...) {
  checks <- x$checks
  status <- ifelse(
    checks$ok,
    "[ OK ]",
    ifelse(checks$required, "[FAIL]", "[NOTE]")
  )
  status[is.na(checks$ok)] <- "[ -- ]"
  cat(sprintf(
    "imuGAP fit checks (%d chain(s), %d post-warmup iterations each):\n",
    x$n_chains,
    x$n_iter
  ))
  value <- format_fit_value(checks$value, checks$check)
  cat(
    sprintf(
      "  %s %s: %s (should be %s)\n",
      status,
      checks$label,
      value,
      checks$target
    ),
    sep = ""
  )
  failed <- checks$check[checks$required & checks$ok %in% FALSE]
  cat(
    if (isTRUE(x$ok)) {
      "Verdict: the fit passed the convergence checks.\n"
    } else {
      paste0(
        "Verdict: estimates may be unreliable. ",
        fit_check_advice(failed),
        "\n"
      )
    }
  )
  invisible(x)
}

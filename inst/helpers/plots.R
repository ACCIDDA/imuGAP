# Plotting helpers, shared by the `imuGAP` vignettes and demos (and available
# to users).
#
# - `plot_series_comparison()`: observation series against their expected
#   values (from `compare_series()`, in `observation_series.R`);
# - `plot_coverage_snapshot()`: coverage by age (points) or age range (segments)
#   and location, e.g. a snapshot of predicted coverage "now".
#
# Both return a `ggplot` object styled with `theme_minimal()` (with black axis
# and facet text) and without a title; customize it by adding layers, scales,
# facets, `theme()` settings, or `labs()`, rather than through arguments.
#
# These functions are deliberately *not* part of the package API: they depend
# on 'ggplot2', which `imuGAP` only suggests. Attach 'data.table' and 'ggplot2'
# (via `library()`) before sourcing this file, e.g.:
#
#   source(system.file(
#     "helpers", "plots.R", package = "imuGAP"
#   ))

#' Plot observation series against their expected values
#'
#' @param comparison the output of `compare_series()`, optionally with added
#'   columns (e.g. a parent location to facet by).
#'
#' @details
#' Each series' expected value is drawn as a dashed line by birth cohort, with
#' its posterior interval as a ribbon (when the interval has width). Observed
#' proportions are drawn as points for single-cohort observations and as
#' horizontal segments spanning their cohorts otherwise; the expected value is
#' placed at the observation's weighted mean cohort. Point shapes distinguish
#' exact observations from lower bounds (right-censored) and upper bounds
#' (left-censored); the shape legend is hidden when all observations are
#' exact. Lines, ribbons, and observations are colored by `label` and
#' grouped by `series`; add e.g. `aes(color = loc_id, fill = loc_id)` to color
#' by location instead. The color legend is untitled, and lists the labels from
#' the highest expected value to the lowest, matching the order of the lines.
#'
#' @return a `ggplot` object.
plot_series_comparison <- function(comparison) {
  cmp <- as.data.table(comparison)
  cmp[, series := factor(series)]
  cmp[,
    censoring := factor(
      fifelse(
        is.na(censored),
        "exact",
        fifelse(censored == 1, "lower bound", "upper bound")
      ),
      levels = c("exact", "lower bound", "upper bound")
    )
  ]
  # order the legend as the lines appear, comparing over the cohorts all labels share
  ends <- cmp[, .(lo = min(cohort_mid), hi = max(cohort_mid)), by = label]
  first <- max(ends$lo)
  last <- min(ends$hi)
  shared <- cmp[cohort_mid >= first & cohort_mid <= last]
  ranked <- (if (nrow(shared)) shared else cmp)[,
    .(value = mean(mean)),
    by = label
  ]
  order_labels <- ranked[order(-value), label]
  # labels without any shared cohort still need a level
  cmp[, label := factor(label, levels = union(order_labels, label))]
  observed <- cmp[!is.na(observed)]

  p <- ggplot(
    cmp,
    aes(x = cohort_mid, group = series, color = label, fill = label)
  )
  if (cmp[, any(lower < upper)]) {
    p <- p +
      geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.15, color = NA)
  }
  if (uniqueN(observed$censoring) == 1L) {
    p <- p + guides(shape = "none")
  }
  p +
    geom_line(aes(y = mean), linetype = "dashed", linewidth = 0.7) +
    geom_segment(
      data = observed[cohort_min < cohort_max],
      aes(x = cohort_min, xend = cohort_max, y = observed, yend = observed),
      linewidth = 1
    ) +
    geom_point(
      data = observed[cohort_min == cohort_max],
      aes(y = observed, shape = censoring),
      size = 2
    ) +
    scale_shape_manual(
      name = "Observation",
      values = c("exact" = 16, "lower bound" = 2, "upper bound" = 6)
    ) +
    labs(
      x = "Birth Cohort",
      y = "Coverage",
      color = NULL,
      fill = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text = element_text(colour = "black"),
      strip.text = element_text(colour = "black")
    )
}

#' Plot coverage by age and location
#'
#' @param coverage a `data.frame` with columns `loc_id`, `age_min`, `age_max`,
#'   `dose`, and `mean`, e.g. `summary()` of an `imugap_predict` object for a
#'   snapshot target, optionally with added columns (e.g. a parent location to
#'   facet by).
#'
#' @details
#' Plots `mean` coverage as color, with ages across and locations down, faceted by
#' dose when more than one dose is present. A prediction for a single time step of age
#' (`age_max = age_min + 1`) is a point at that age; a prediction for a wider age
#' range `[age_min, age_max)` is a line segment from its first to its last whole
#' age (`age_min` to `age_max - 1`). The color runs from magenta (low coverage)
#' through tan at 95% to green (high coverage), on the logit scale, with limits
#' symmetric about 95% on that scale so equal color steps above and below 95%
#' represent equal changes in log-odds. Points and segments have a dark outline, so
#' that the light colors near 95% stay visible.
#'
#' @return a `ggplot` object.
plot_coverage_snapshot <- function(coverage) {
  dt <- as.data.table(coverage)
  center <- 0.95
  # symmetric limits about `center` on the logit scale, covering the data
  eps <- 1e-6
  half_width <- max(abs(
    qlogis(pmin(pmax(dt$mean, eps), 1 - eps)) - qlogis(center)
  ))
  limits <- plogis(qlogis(center) + c(-1, 1) * half_width)
  breaks <- c(0.5, 0.75, 0.9, center, 0.98, 0.99, 0.995)
  outline <- "grey30"
  spans <- dt[age_max - age_min > 1]
  singles <- dt[age_max - age_min <= 1]
  p <- ggplot(dt, aes(y = loc_id)) +
    # a slightly wider segment underneath outlines each colored segment
    geom_segment(
      data = spans,
      aes(x = age_min, xend = age_max - 1, yend = loc_id),
      color = outline,
      linewidth = 2.6
    ) +
    geom_segment(
      data = spans,
      aes(x = age_min, xend = age_max - 1, yend = loc_id, color = mean),
      linewidth = 1.8
    ) +
    geom_point(
      data = singles,
      aes(x = age_min, fill = mean),
      shape = 21,
      color = outline,
      size = 2.8
    ) +
    scale_x_continuous(breaks = seq(min(dt$age_min), max(dt$age_max) - 1)) +
    scale_fill_gradient2(
      name = "Coverage",
      low = "#C51B7D",
      mid = "#E3CFA4",
      high = "#4D9221",
      midpoint = center,
      transform = "logit",
      limits = limits,
      breaks = breaks[breaks >= limits[1] & breaks <= limits[2]],
      labels = scales::label_percent(accuracy = 0.1, drop0trailing = TRUE),
      aesthetics = c("colour", "fill")
    ) +
    labs(x = "Age", y = NULL) +
    theme_minimal() +
    theme(
      axis.text = element_text(colour = "black"),
      strip.text = element_text(colour = "black"),
      panel.grid.minor = element_blank()
    )
  if (uniqueN(dt$dose) > 1L) {
    p <- p + facet_wrap(~dose, labeller = label_both)
  }
  p
}

# imuGAP: start-to-finish analysis
#
# This demo runs the analysis from the introductory vignette,
# `vignette("imuGAP", package = "imuGAP")`: fit the model to the bundled
# example data, predict both the observation series and coverage "now" for
# every location, compare the observation series with their predicted trends,
# and plot coverage now by age for each school. Replace the example data with
# your own inputs to adapt it.
#
# The plotting and series helpers are not part of the package API; they are
# scripts installed with the package (`helpers/observation_series.R` and
# `helpers/plots.R`, located with `system.file()`), which you can copy and
# adapt.
#
# Run with: demo("imuGAP", package = "imuGAP")

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop(
    "This demo requires the 'ggplot2' package; ",
    "install it with install.packages(\"ggplot2\").",
    call. = FALSE
  )
}

library(imuGAP)
library(data.table)
library(ggplot2)

for (helper in c("observation_series.R", "plots.R")) {
  source(system.file("helpers", helper, package = "imuGAP", mustWork = TRUE))
}

# Wait for <Return> between figures when run interactively via
# `demo(..., ask = TRUE)` (the interactive default); never blocks otherwise.
pause <- function() {
  if (interactive() && isTRUE(getOption("device.ask.default"))) {
    invisible(readline("\nPress <Return> to continue: "))
  }
}

# --- 1. Inputs ---------------------------------------------------------------
data("locations_sim", package = "imuGAP")
data("observations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")

locs <- canonicalize_locations(locations_sim)
obs <- canonicalize_observations(observations_sim)
pops <- canonicalize_populations(
  populations_sim,
  observations_sim,
  locations_sim
)

# --- 2. Fit the model --------------------------------------------------------
#
# Fitting takes several minutes, so by default this demo loads `fit_sim`, a fit
# bundled with the package that was made by exactly this `sampling()` call. To
# run the fit yourself, set `run_fit <- TRUE`.
run_fit <- FALSE
if (run_fit) {
  fit_sim <- sampling(
    observations = observations_sim,
    populations = populations_sim,
    locations = locations_sim,
    stan_opts = stan_options(
      chains = 4L,
      iter = 1000L,
      threading = TRUE,
      seed = 1L
    )
  )
} else {
  data("fit_sim", package = "imuGAP")
}

# --- 3. Define prediction targets --------------------------------------------
#
# Validation target: replicate each observation series over the cohorts where
# it is observed, to compare the fit with the data.
series_target <- create_series_target(pops)

# Out-of-sample target: coverage "now". A snapshot shows every age at a single
# point in time (birth cohort + age). In snapshot mode, `cohort` is the
# reference cohort: the birth cohort of the oldest age at that time. Target
# "now" as the latest time the fit covers every age: the last modeled birth
# cohort at the youngest age, which places the oldest age `diff(range(ages))`
# cohorts earlier.
ages <- 2:18
reference_cohort <- max(populations_sim$cohort) - diff(range(ages))
target_sim <- create_target(
  location = locs$loc_id,
  age_min = ages,
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)

# --- 4. Predict coverage ------------------------------------------------------
series_preds <- predict(fit_sim, target = series_target, posterior_size = 100)
predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)

# --- 5. Compare observation series with predicted trends ---------------------
#
# Pair each series' expected values with its observations.
series_cmp <- compare_series(
  obs,
  pops,
  summarise_series(series_preds, series_target)
)
# add each location's layer and parent, for selecting and faceting
series_cmp[locs, on = .(loc_id), `:=`(layer = i.layer, parent_id = i.parent_id)]

# State-wide observation series
p_state <- plot_series_comparison(series_cmp[layer == 1L]) +
  coord_cartesian(ylim = c(0.75, 1))
print(p_state)
pause()

# County observation series (right-censored: lower bounds on coverage)
p_county <- plot_series_comparison(series_cmp[layer == 2L]) +
  facet_wrap(~loc_id) +
  coord_cartesian(ylim = c(0.6, 1)) +
  theme(legend.position = "bottom")
print(p_county)
pause()

# Kindergarten enrollment series by school, faceted by county (some schools
# over-report: upper bounds on coverage)
p_school <- plot_series_comparison(series_cmp[layer == 3L]) +
  aes(color = loc_id, fill = loc_id) +
  facet_wrap(~parent_id) +
  guides(color = "none", fill = "none") +
  theme(legend.position = "bottom")
print(p_school)
pause()

# --- 6. Coverage now, by age and school --------------------------------------
#
# Two-dose coverage for school-age children (ages 5 to 18), from the snapshot
# predictions, with schools grouped by county.
summary_predict <- summary(predict_sim)
school_now <- summary_predict[
  locs[layer == 3L, .(loc_id, county = parent_id)],
  on = .(loc_id)
][dose == 2 & age_min >= 5]
p_now <- plot_coverage_snapshot(school_now) +
  facet_grid(county ~ ., scales = "free_y", space = "free_y")
print(p_now)

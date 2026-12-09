# Compare the example observations with the true (latent) coverage
#
# The bundled example data are simulated, so the true coverage is known:
# `latent_params_sim$coverage` gives it for every location, birth cohort, age,
# and dose. This demo compares each series of observations with its expected
# value under that true coverage, at the state, county, and school levels. For
# the same comparison against a model fit, see `demo("imuGAP", package =
# "imuGAP")`.
#
# The series and plotting helpers are not part of the package API; they are
# scripts installed with the package (`helpers/observation_series.R` and
# `helpers/plots.R`, located with `system.file()`), which you can copy and
# adapt.
#
# Run with: demo("observations_vs_latent", package = "imuGAP")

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

data("locations_sim", package = "imuGAP")
data("observations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")
data("latent_params_sim", package = "imuGAP")

locs <- canonicalize_locations(locations_sim)
obs <- canonicalize_observations(observations_sim)
pops <- canonicalize_populations(
  populations_sim,
  observations_sim,
  locations_sim
)

# Expected value of each observation series under the true coverage: the same
# helpers accept model predictions instead (see the "imuGAP" demo).
series_target <- create_series_target(pops)
truth_cmp <- compare_series(
  obs,
  pops,
  summarise_series(latent_params_sim$coverage, series_target)
)
truth_cmp[locs, on = .(loc_id), `:=`(layer = i.layer, parent_id = i.parent_id)]

# --- State level -------------------------------------------------------------
#
# The result is a regular ggplot: add layers, scales, and coordinate limits as
# usual. Here, a gray line adds the true lifetime uptake propensity (1 - phi).
propensity <- data.table(
  cohort = seq_along(latent_params_sim$phi_state),
  value = 1 - latent_params_sim$phi_state
)
p_state <- plot_series_comparison(truth_cmp[layer == 1L]) +
  geom_line(
    data = propensity,
    aes(x = cohort, y = value),
    inherit.aes = FALSE,
    color = "gray40",
    linetype = "dashed",
    linewidth = 0.8,
    alpha = 0.5
  ) +
  coord_cartesian(ylim = c(0.75, 1))
print(p_state)
pause()

# --- County level ------------------------------------------------------------
#
# County middle school surveys are right-censored: they count children with
# all required vaccines, a lower bound on coverage of this one.
p_county <- plot_series_comparison(truth_cmp[layer == 2L]) +
  facet_wrap(~loc_id) +
  coord_cartesian(ylim = c(0.6, 1)) +
  theme(legend.position = "bottom")
print(p_county)
pause()

# --- School level ------------------------------------------------------------
#
# Some schools over-report kindergarten coverage, so their records are
# left-censored: upper bounds on coverage.
p_school <- plot_series_comparison(truth_cmp[layer == 3L]) +
  aes(color = loc_id, fill = loc_id) +
  facet_wrap(~parent_id) +
  guides(color = "none", fill = "none") +
  theme(legend.position = "bottom")
print(p_school)

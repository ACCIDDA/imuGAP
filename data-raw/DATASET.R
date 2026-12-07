# Part A of the package-data pipeline: simulate the *_sim inputs and the static
# latent-parameter fixture (observations_sim, populations_sim, locations_sim,
# latent_params_sim), which are tracked in git. Part B (data-raw/fit_data.R)
# fits the model to these tracked inputs to build the fit-derived artifacts
# (fit_sim/target_sim/predict_sim and the 1-/2-layer variants), which are
# gitignored and regenerated in CI. latent_params_sim's parameters and its
# (analytic, fit-free) coverage are simulation properties, not fit outputs, so
# it is tracked here (#105). Run with `just data` (or `just data-inputs` for
# this step alone).
#
# Re-run this script whenever data-raw/dataset_helpers.R changes the simulated
# process, so the tracked data stay reproducible from the current helpers.

# Load only the packages this script actually uses. If you attach e.g. the
# full tidyverse, you'll pull in lubridate; lubridate then gets captured in the
# fitted model's `@.MISC` environment and baked into data/fit_sim.rda, tripping
# R CMD check's "namespace references in data files".
library(data.table)

# Load the package's R code without compiling the Stan models: the simulation
# only needs plain-R helpers (create_observation_populations(), create_target()).
# pkgload::load_code() fails on a fresh session with pkgload >= 1.3, and
# load_all() needs the compiled Stan models. R/stanmodels.R is skipped because
# it loads those compiled modules.
r_files <- setdiff(
  list.files("R", pattern = "[.]R$", full.names = TRUE),
  file.path("R", "stanmodels.R")
)
for (f in r_files) {
  source(f, local = environment())
}

# Source simulation helper functions; their imuGAP:::fn() calls refer to the
# functions sourced above.
helpers <- readLines(file.path("data-raw", "dataset_helpers.R"))
eval(parse(text = gsub("imuGAP:::", "", helpers, fixed = TRUE)))

# Run simulation pipeline under current latent model
setup <- get_simulation_setup(
  seed = 93254,
  sigma_sch = 0.8,
  sigma_cnty = 0.4
)
latent <- generate_latent_current(setup)
sim_data <- simulate_observations_from_latent(
  setup,
  latent,
  uncensored = FALSE,
  noiseless = FALSE
)
sim_data_noiseless <- simulate_observations_from_latent(
  setup,
  latent,
  uncensored = FALSE,
  noiseless = TRUE
)

observations_sim <- sim_data$observations_sim
observations_sim_noiseless <- sim_data_noiseless$observations_sim
populations_sim <- sim_data$populations_sim
locations_sim <- sim_data$locations_sim
latent_params_sim <- sim_data$latent_params_sim

# Create imugap input package data objects
usethis::use_data(observations_sim, overwrite = TRUE, compress = "xz")
usethis::use_data(
  observations_sim_noiseless,
  overwrite = TRUE,
  compress = "xz"
)
usethis::use_data(populations_sim, overwrite = TRUE, compress = "xz")
usethis::use_data(locations_sim, overwrite = TRUE, compress = "xz")
usethis::use_data(latent_params_sim, overwrite = TRUE, compress = "xz")

cat("Package data objects updated successfully.\n")

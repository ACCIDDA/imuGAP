# Example Simulated Observations (Noiseless)

A noiseless counterpart to `observations_sim` where every observation
count (`positive`) is set to its rounded expected value
(`round(sample_n * p)`) under the same latent parameters, population
structure, and censoring scheme.

## Format

A `[data.table()]` with the same schema and dimensions as
`observations_sim`.

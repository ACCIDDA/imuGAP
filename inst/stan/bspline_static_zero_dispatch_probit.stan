functions {
  #include functions/convenience.stan
  #include functions/link/probit.stan
  #include functions/guess/dispatch_probit.stan
  #include functions/solvers/dispatch.stan
  #include functions/layer_offsets.stan
  #include functions/layer_offsets_dispatch.stan
  #include functions/unrolled_dose_static_lambda.stan
  #include functions/censored_split_precomp.stan
  #include functions/observation_likelihood_reduce.stan
  #include functions/pointwise_log_lik.stan
}
data {
  #include data/shared.stan
  #include data/locations.stan
  #include data/guesser.stan
  #include data/solver.stan
  #include data/uncensored/weights_location.stan
  #include data/right/weights_location.stan
  #include data/left/weights_location.stan
  #include data/bspline.stan
}
transformed data {
  #include transformed_data/common_indices.stan
  #include transformed_data/right/observations.stan
  #include transformed_data/layer_indices.stan
  #include transformed_data/layer_phi_lookup.stan
  #include transformed_data/censored_split.stan
}
parameters {
  #include parameters/bspline.stan
  #include parameters/layer_offsets.stan
  #include parameters/static_lambda.stan
}
transformed parameters {
  #include transformed_parameters/bspline.stan
  #include transformed_parameters/layer_offsets_dispatch.stan
}
model {
  if (!predict_mode) {
    #include model/bspline.stan
    #include model/static_lambda.stan
    #include model/layer_offsets.stan
    #include model/hierarchical_phi.stan
    #include model/observation_likelihood.stan
  }
}
generated quantities {
  vector[predict_mode ? n_obs_total : 0] p_obs;
  vector[compute_log_lik ? n_obs_total : 0] log_lik;
  if (predict_mode || compute_log_lik) {
    #include model/hierarchical_phi.stan
    #include generated_quantities/p_obs.stan
    if (predict_mode) {
      // all streams, in the order of `log_lik`; empty streams add nothing
      p_obs = append_row(
        append_row(
          append_row(p_obs_unmixed_uncensored, p_obs_mixed_uncensored),
          append_row(p_obs_unmixed_right, p_obs_mixed_right)
        ),
        append_row(p_obs_unmixed_left, p_obs_mixed_left)
      );
    }
    if (compute_log_lik) {
      #include generated_quantities/pointwise_log_lik.stan
    }
  }
}

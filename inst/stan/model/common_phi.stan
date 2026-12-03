vector[n_doses * n_intervals] unrolled_dose_probs =
  unrolled_dose(n_intervals, n_doses, dt_vec, dose_sched, lambda_raw);
vector[num_elements(phi)] one_minus_phi = 1.0 - phi;

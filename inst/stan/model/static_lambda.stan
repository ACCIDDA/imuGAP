
    // PRIOR - lambda; relatively strong prior belief that ~95% coverage is achieved in one
    // time step (so its meaning depends on the user's time unit)
    // mean of 3 => 1 - exp(-3*1) == ~ 0.95
    lambda_raw ~ normal(log(3), 1);

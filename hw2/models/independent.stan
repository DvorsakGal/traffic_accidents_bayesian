data {
  int<lower=1> N;
  int<lower=1> J;
  array[N] int<lower=1, upper=J> unit_id;
  array[N] int<lower=0> y;
  vector[N] log_pop_100k;
}

parameters {
  vector[J] alpha; //independent log-rate per unit
}

model {
  alpha ~ normal(1.5, 1.0);
  y ~ poisson_log(log_pop_100k + alpha[unit_id]);
}

generated quantities {
  vector[J] rate = exp(alpha);
  array[N] int y_rep;
  vector[N] log_lik;
  for (n in 1:N) {
    real eta = log_pop_100k[n] + alpha[unit_id[n]];
    y_rep[n] = poisson_log_rng(eta);
    log_lik[n] = poisson_log_lpmf(y[n] | eta);
  }
}
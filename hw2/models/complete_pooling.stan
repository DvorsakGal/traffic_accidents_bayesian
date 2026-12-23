data {
  int<lower=1> N;
  array[N] int<lower=0> y;
  vector[N] log_pop_100k;
}
parameters {
  real alpha; //national log-rate per 100k
}

model {
  alpha ~ normal(1.5, 1.0);
  y ~ poisson_log(log_pop_100k + alpha);
}

generated quantities{
  real rate_slovenia = exp(alpha);
  array[N] int y_rep;
  vector[N] log_lik;
  for(n in 1:N) {
    real eta = log_pop_100k[n] + alpha;
    y_rep[n] = poisson_log_rng(eta);
    log_lik[n] = poisson_log_lpmf(y[n] | eta);
  }
}
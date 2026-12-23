data {
  int<lower=1> N;
  int<lower=1> J;
  array[N] int<lower=1, upper=J> unit_id;
  array[N] int<lower=0> y;
  vector[N] log_pop_100k;
  int<lower=0, upper=1> prior_only; // 1 = prior predictive check, 0 = fit data
}

parameters {
  real mu;                 // national mean log-rate
  real<lower=0> sigma;     // between-unit SD of log-rates
  vector[J] z;             // standardized unit effects
}

transformed parameters {
  vector[J] alpha = mu + sigma * z; // unit-level log-rates, to je trick za efficient mcmc sampling
  // same as alpha ~ normal(mu, sigma);
}

model {
  // Weakly informative priors:
  // mu ~ normal(1.5, 1) => 95% prior rate roughly 0.6 to 33 per 100k
  // sigma ~ normal(0, 0.5) => allows units to differ by ~2-3x without exploding
  mu ~ normal(1.5, 1.0);
  sigma ~ normal(0, 0.5);
  z ~ std_normal();
  
  if (prior_only == 0) {
    y ~ poisson_log(log_pop_100k + alpha[unit_id]);
  }
}

generated quantities {
  vector[J] rate = exp(alpha);
  real rate_slovenia = exp(mu);
  array[N] int y_rep;
  vector[N] log_lik;
  for (n in 1:N) {
    real eta = log_pop_100k[n] + alpha[unit_id[n]];
    y_rep[n] = poisson_log_rng(eta);
    log_lik[n] = poisson_log_lpmf(y[n] | eta);
  }
}


// In short: No pooling assumes $\sigma = \infty$ (units have nothing in common), complete pooling
// assumes $\sigma = 0$ (all units are identical), and the hierarchical model lets the data estimate
// $\sigma$ to find the optimal balance between the two.
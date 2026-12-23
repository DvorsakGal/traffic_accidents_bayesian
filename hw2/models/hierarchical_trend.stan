data {
  int<lower=1> N;
  int<lower=1> J;
  array[N] int<lower=1, upper=J> unit_id;
  array[N] int<lower=0> y;
  vector[N] log_pop_100k;
  vector[N] year_c; // year - 2024
  //prediction inputs for MB
  int<lower=1, upper = J> mb_id; // unit id for mb
  real mb_log_pop_next; // log(population/100,000) for mb
  real year_c_next; // 1 for 2025 (or 2 for 2026)
}

parameters {
  real mu;                 // national mean log-rate
  real<lower=0> sigma;     // between-unit SD of log-rates
  vector[J] z;             // standardized unit effects
  real beta;               // annual log-rate trend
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
  beta ~ normal(0, 0.2); // weakly informative prior around 0% change/yr

  y ~ poisson_log(log_pop_100k + alpha[unit_id] + beta * year_c);
}

generated quantities {
  // Annual percentage change in road death rate
  real pct_change_per_year = (exp(beta) - 1) * 100;
  // Prediction for Maribor next year
  real eta_mb_next = mb_log_pop_next + alpha[mb_id] + beta * year_c_next;
  real mu_mb_next  = exp(eta_mb_next);              // expected deaths (continuous)
  int y_mb_next    = poisson_log_rng(eta_mb_next);  // predicted deaths (integer count)

  // For LOO-CV comparison against the no-trend hierarchical model
  vector[N] log_lik;
  for (n in 1:N) {
    real eta = log_pop_100k[n] + alpha[unit_id[n]] + beta * year_c[n];
    log_lik[n] = poisson_log_lpmf(y[n] | eta);
  }
}

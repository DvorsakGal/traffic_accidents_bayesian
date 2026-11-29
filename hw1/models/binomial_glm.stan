data {
  int<lower=1> n;   //num of aggregated rows
  int<lower=1> k;   //num of predictors (columns in mtx X)
  matrix[n, k] X;
  array[n] int<lower=0> N;   //total drivers per row
  array[n] int<lower=0> y; //ksi count per row (successes)
}

parameters {
  real alpha;   //intercept
  vector[k] beta;   //slopes for predictors
}

model {
  //weakly informative priors
  alpha ~ normal(0, 2.5);
  beta ~ normal(0, 1.5);
  
  //likelihood (binomial with logit link)
  y ~ binomial_logit(N, alpha + X * beta);
}
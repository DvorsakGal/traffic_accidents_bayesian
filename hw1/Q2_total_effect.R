library(cmdstanr)
library(ggplot2)
library(posterior)
library(bayesplot)
library(mcmcse)
library(tidyverse)
library(HDInterval)


data <- read_delim(here::here("hw1", "data", "road_accidents.csv"), delim = ",", show_col_types = FALSE)

# create ksi column 
data <- data |> 
  mutate(
    ksi = killed + seriously_injured,
    alcohol = factor(alcohol, levels = c("no", "yes")),
    night = factor(night, levels = c("no", "yes")),
    age = factor(age, levels = c("18-24", "25-34", "35-49", "50-64", "65+"))
  )

# build design matrix for Question 2 (Total Effect: alcohol + night + age)
# [, -1] drops the intercept column because Stan has its own 'alpha' parameter
X <- model.matrix(~ alcohol + night + age, data = data)[, -1]

colnames(X) # to know which beta[j] corresponds to which column

#--------------PRIOR PREDICTIVE CHECK---------------------
set.seed(1)
n_sim <- 1000
alpha_prior <- rnorm(n_sim, mean = 0, sd = 2.5)
beta_prior <- matrix(rnorm(n_sim * ncol(X), mean = 0, sd = 1.5),
                     nrow = n_sim, ncol = ncol(X))

# simulate KSI probability for a sober vs. drunk driver (reference age/daytime)
p_sober_prior <- plogis(alpha_prior)
p_alc_prior <- plogis(alpha_prior + beta_prior[, 1])

# visualize prior predicted probabilities (should cover plausible range, not just 0/1)
ggplot(tibble(p = p_sober_prior), aes(x = p)) +
  geom_histogram(bins = 30, fill = "skyblue", color = "white") +
  theme_minimal() +
  labs(title = "Prior predictive check: baseline KSI probability",
       x = "Simulated P(ksi)", y = "Count")

#------------------COMPILING AND FITTING THE MODEL--------------
model <- cmdstan_model(here::here("hw1", "models", "binomial_glm.stan"))

stan_data <- list(
  n = nrow(data),
  k = ncol(X),
  X = X,
  N = data$drivers,
  y = data$ksi
)

#fitting by running MCMCs (4 by default)
fit_total <- model$sample(
  data = stan_data,
  seed = 1
)

#-------------------DIAGNOSTICS--------------------------
mcmc_trace(fit_total$draws(c("alpha", "beta")))

# summary (check rhat ~ 1.00 and high ess_bulk / ess_tail)
fit_total$summary()


#-----------------POSTERIOR CHECKING-------------------
#extract posterior draws
draws <- as_draws_df(fit_total$draws())
alpha_draws <- draws$alpha
beta_draws  <- as.matrix(draws[, paste0("beta[", 1:ncol(X), "]")])

#compute predicted probabilities for every draw (4000 x 180 mtx)
p_draws <- plogis(alpha_draws + beta_draws %*% t(X))

#simulate new ksi counts (y_rep) from binomial dist
set.seed(1)
n_draws <- nrow(p_draws)
y_rep <- matrix(
  rbinom(n_draws * nrow(data), size = rep(data$drivers, each = n_draws), prob = p_draws),
  nrow = n_draws,
  ncol = nrow(data)
)

# aggregate observed vs. predicted KSI rates by (alcohol, night, age)
group_id <- interaction(data$alcohol, data$night, data$age, sep = " | ")
groups <- unique(group_id)

ppc_df <- map_dfr(groups, function(g){
  idx <- which(group_id == g)
  obs_rate <- sum(data$ksi[idx]) / sum(data$drivers[idx])
  sim_rates <- rowSums(y_rep[, idx, drop = FALSE]) / sum(data$drivers[idx])
  ci <- hdi(sim_rates, credMass = 0.95)
  
  tibble(
    group = g,
    obs = obs_rate,
    pred_mean = mean(sim_rates),
    lower = ci["lower"],
    upper = ci["upper"]
  )
})

# plot observed (red dots) vs. 95% posterior predictive intervals (blue bars)
ggplot(ppc_df, aes(x = reorder(group, obs), y = pred_mean)) +
  geom_pointrange(aes(ymin = lower, ymax = upper), color = "steelblue") +
  geom_point(aes(y = obs), color = "firebrick", size = 2) +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Posterior Predictive Check (total effect model)",
    subtitle = "Red = Observed KSI rate | Blue = 95% Posterior Predictive Interval",
    x = "Alcohol | Night | Age",
    y = "KSI Probability"
  )

#---------------estimating relative risk for the total model-----------------------
# create counterfactual design matrices
X_sober <- X
X_sober[, "alcoholyes"] <- 0
X_alc <- X
X_alc[, "alcoholyes"] <- 1

# predict probabilities for every row and every posterior draw
p_sober_mtx <- plogis(alpha_draws + beta_draws %*% t(X_sober))
p_alc_mtx <- plogis(alpha_draws + beta_draws %*% t(X_alc))

# weighted average probability across all drivers for each posterior draw
weights <- data$drivers / sum(data$drivers)
p_sober_avg <- as.vector(p_sober_mtx %*% weights)
p_alc_avg <- as.vector(p_alc_mtx %*% weights)
# compute Relative Risk (probability ratio) and Risk Difference
rel_risk  <- p_alc_avg / p_sober_avg
risk_diff <- p_alc_avg - p_sober_avg

#summarise
mean(rel_risk)
hdi(rel_risk, credMass = 0.95)

mean(risk_diff)
hdi(risk_diff, credMass = 0.95)

# quick check: compare with the Odds Ratio exp(beta[1])
odds_ratio <- exp(draws$`beta[1]`)
mean(odds_ratio)
hdi(odds_ratio, credMass = 0.95)



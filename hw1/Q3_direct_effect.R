# reference levels: seat_belt = "yes", speeding = "no"
data <- data |>
  mutate(
    seat_belt = factor(seat_belt, levels = c("yes", "no", "unknown")),
    speeding = factor(speeding, levels = c("no", "yes"))
  )

# design matrix for Q3
X_dir <- model.matrix(~ alcohol + night + age + seat_belt + speeding, data = data)[, -1]
colnames(X_dir)

#Fit the exact same Stan model
stan_data_dir <- list(
  n = nrow(data),
  k = ncol(X_dir),
  X = X_dir,
  N = data$drivers,
  y = data$ksi
)

fit_direct <- model$sample(
  data = stan_data_dir,
  seed = 1
)

# Diagnostics
mcmc_trace(fit_direct$draws(c("alpha", "beta")))
fit_direct$summary()

# Counterfactual predictions: seat_belt = "yes" AND speeding = "no"
draws_dir <- as_draws_df(fit_direct$draws())
alpha_dir <- draws_dir$alpha
beta_dir  <- as.matrix(draws_dir[, paste0("beta[", 1:ncol(X_dir), "]")])

# Start from X_dir, then fix seat_belt = "yes" (0, 0) and speeding = "no" (0)
X_base <- X_dir
X_base[, "seat_beltno"]      <- 0
X_base[, "seat_beltunknown"] <- 0
X_base[, "speedingyes"]      <- 0

X_sober_dir <- X_base
X_sober_dir[, "alcoholyes"] <- 0

X_alc_dir <- X_base
X_alc_dir[, "alcoholyes"] <- 1

# Predict probabilities and take driver-weighted averages
p_sober_dir <- as.vector(plogis(alpha_dir + beta_dir %*% t(X_sober_dir)) %*% weights)
p_alc_dir   <- as.vector(plogis(alpha_dir + beta_dir %*% t(X_alc_dir)) %*% weights)

# Direct Relative Risk and Risk Difference
rr_direct <- p_alc_dir / p_sober_dir
rd_direct <- p_alc_dir - p_sober_dir

mean(rr_direct); hdi(rr_direct, credMass = 0.95)
mean(rd_direct); hdi(rd_direct, credMass = 0.95)

# Odds ratio sanity check
or_direct <- exp(draws_dir$`beta[1]`)
mean(or_direct); hdi(or_direct, credMass = 0.95)

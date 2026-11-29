data <- data |>
  mutate(blood_test = factor(blood_test, levels = c("no", "yes")))

# Design matrix with all variables
X_all <- model.matrix(~ alcohol + night + age + seat_belt + speeding + blood_test, data = data)[, -1]

stan_data_all <- list(
  n = nrow(data),
  k = ncol(X_all),
  X = X_all,
  N = data$drivers,
  y = data$ksi
)

fit_all <- model$sample(
  data = stan_data_all,
  seed = 1
)


# summary and odds ratio for alcohol (beta[1])
fit_all$summary()

draws_all <- as_draws_df(fit_all$draws())
or_all <- exp(draws_all$`beta[1]`)
mean(or_all)
hdi(or_all, credMass = 0.95)

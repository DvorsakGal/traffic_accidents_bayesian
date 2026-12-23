df <- read_delim(here::here("hw2","data", "road_deaths.csv"), delim = ",", show_col_types = FALSE) |>
  mutate(
    unit_id = as.integer(factor(unit)),
    log_pop_100k = log(population / 100000),
    year_c = year - 2024
  )

# Get Maribor's unit_id and 2024 population
mb_info <- df |>
  filter(unit == "Maribor", year == 2024)

stan_data_trend <- list(
  N = nrow(df),
  J = max(df$unit_id),
  unit_id = df$unit_id,
  y = df$killed,
  log_pop_100k = df$log_pop_100k,
  year_c = df$year_c,
  mb_id = mb_info$unit_id,
  mb_log_pop_next = log(mb_info$population / 100000),
  year_c_next = 3 # 2025 (change to 2 if predicting 2026)
)

mod_trend <- cmdstan_model(here::here("hw2", "models", "hierarchical_trend.stan"))

fit_trend <- mod_trend$sample(
  data = stan_data_trend,
  chains = 4,
  parallel_chains = 4,
  seed = 123
)

# 1. Check diagnostics & trend estimate
fit_trend$cmdstan_diagnose()
fit_trend$summary(c("beta", "pct_change_per_year", "mu_mb_next", "y_mb_next"))

# 2. Verify with LOO-CV that adding the time trend improves the model
loo_trend <- fit_trend$loo()
loo_compare(loo_hier, loo_trend) # comparing against Q2's fit_hier


#----------------PREDICTING AND QUANTIFYING UNCERTAINTY--------------
# Extract posterior predictive draws for Maribor
y_pred_mb <- as.numeric(fit_trend$draws("y_mb_next", format = "matrix"))

# Probability table for exact counts
prob_table <- tibble(deaths = y_pred_mb) |>
  count(deaths) |>
  mutate(prob = n / sum(n))

print(prob_table)

# Useful summary probabilities for your report text
mean(y_pred_mb)                        # Posterior predictive mean
quantile(y_pred_mb, c(0.05, 0.5, 0.95)) # 90% prediction interval
mean(y_pred_mb == 0)                   # Probability of 0 deaths
mean(y_pred_mb >= 5)                   # Probability of 5 or more deaths

# Bar plot of the posterior predictive distribution for Maribor
ggplot(prob_table, aes(x = deaths, y = prob)) +
  geom_col(fill = "steelblue", alpha = 0.85) +
  scale_x_continuous(breaks = 0:max(prob_table$deaths)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Predicted Road Deaths in Maribor Next Year",
    subtitle = "Posterior predictive distribution from the hierarchical Poisson model with time trend",
    x = "Number of people killed",
    y = "Probability"
  ) +
  theme_minimal()

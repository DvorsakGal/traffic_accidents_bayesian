library(cmdstanr)
library(ggplot2)
library(posterior)
library(bayesplot)
library(mcmcse)
library(tidyverse)
library(HDInterval)
library(loo)
# 3 modeli; complete pooling, compeltely independent, hierarchical
# Hierarhija: death events za vsako obcino, za vsako leto od 09-24, obcine sestavljajo Slovenijo
# torej slovenija je omega, obcina je theta, kill count je thetaS

#potrebno je vizualizirat trend
kill_counts <- df |> group_by(year) |> summarise(total_killed = sum(killed))

ggplot(data = kill_counts, mapping = aes(x = year, y = total_killed)) +
  geom_point() +
  theme_minimal()

#kill counts are on a downtrend


data <- read_delim(here::here("hw2","data", "road_deaths.csv"), delim = ",", show_col_types = FALSE) |>
  mutate(
    unit_id = as.integer(factor(unit)),
    log_pop_100k = log(population/100000) #offset
  )

#aggregate per unit across all years
unit_summary <- data |>
  group_by(unit_id, unit) |>
  summarise(
    total_killed = sum(killed),
    total_pop_100k = sum(population)/100000,
    obs_rate = total_killed / total_pop_100k,
    mean_pop = mean(population),
    .groups = "drop"
    )

# --- UNIMODALITY CHECK ---
# Check if the distribution of unit-level log rates looks unimodal
# (justifying a single Normal(mu, sigma) hierarchical prior)
ggplot(unit_summary, aes(x = log(obs_rate))) +
  geom_histogram(aes(y = after_stat(density)), bins = 15, fill = "steelblue", alpha = 0.6) +
  geom_density(color = "darkblue", linewidth = 1) +
  labs(
    title = "Dist of observed log death rates (09-24)",
    x = "log(Deaths per 100,000 inhabitants)",
    y = "Density"
  ) +
  theme_minimal()
#given the plot a single normal hierarchical prior makes sense

#-----------WORKING WITH MODELS------------
stan_data <- list(
  N = nrow(data),
  J = max(data$unit_id),
  unit_id = data$unit_id,
  y = data$killed,
  log_pop_100k = data$log_pop_100k,
  prior_only = 1
)

#compile models
mod_pooling <- cmdstan_model(here::here("hw2", "models", "complete_pooling.stan"))
mod_indep <- cmdstan_model(here::here("hw2", "models", "independent.stan"))
mod_hier <- cmdstan_model(here::here("hw2", "models", "hierarchical.stan"))

# PRIOR CHECKING
fit_prior <- mod_hier$sample(
  data = stan_data,
  chains = 4, parallel_chains = 4, iter_sampling = 500, seed = 123
)

prior_rates <- fit_prior$draws("rate", format = "matrix")
quantile(prior_rates, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
# Plot prior predictive distribution of max deaths in a single unit-year
y_prior <- fit_prior$draws("y_rep", format = "matrix")
ppc_stat(df$killed, y_prior[1:500, ], stat = "max") +
  xlim(0, 150) +
  labs(title = "Prior Predictive Check: Max Deaths in a Single Unit-Year")


#------------FITTING MODELS------------
stan_data$prior_only <- 0

fit_pooling <- mod_pooling$sample(
  data = stan_data, chains = 4, parallel_chains = 4, seed = 123
)
fit_indep <- mod_indep$sample(
  data = stan_data, chains = 4, parallel_chains = 4, seed = 123
)
fit_hier <- mod_hier$sample(
  data = stan_data, chains = 4, parallel_chains = 4, seed = 123
)
#----------MCMC DIAGNOSTICS---------------
fit_hier$cmdstan_diagnose()
fit_indep$cmdstan_diagnose()
fit_hier$summary(c("mu", "sigma", "rate_slovenia"))
fit_pooling$summary(c("alpha", "rate_slovenia"))
mean(fit_indep$summary("rate")$mean)
#traceplot
mcmc_trace(fit_hier$draws(c("mu", "sigma")))


#----------POSTERIOR CHECKING & MODEL COMPARISON-------------
y_rep_hier <- fit_hier$draws("y_rep", format = "matrix")
# 1. Overall count distribution (bars = observed, points = predicted)
ppc_bars(df$killed, y_rep_hier[1:200, ]) +
  xlim(-0.5, 15.5) +
  labs(title = "Posterior Predictive Check: Distribution of Annual Deaths")
# 2. Proportion of zeros (crucial for rare-event count data!)
prop_zero <- function(x) mean(x == 0)
ppc_stat(df$killed, y_rep_hier, stat = "prop_zero") +
  labs(title = "PPC: Proportion of Unit-Years with Zero Deaths")

# 3. Compare all 3 models using LOO-CV (elpd_diff)
loo_complete <- fit_pooling$loo()
loo_no_pool  <- fit_indep$loo()
loo_hier     <- fit_hier$loo()

loo_compare(loo_complete, loo_no_pool, loo_hier)


# --------------USEFUL PLOTS------------- 
# 1. Shrinkage plot
hier_est <- fit_hier$summary("rate", mean, ~quantile(.x, probs = c(0.05, 0.95))) %>%
  mutate(unit_id = row_number()) %>%
  rename(hier_mean = mean, q05 = `5%`, q95 = `95%`)

no_pool_est <- fit_indep$summary("rate", mean) %>%
  mutate(unit_id = row_number()) %>%
  rename(no_pool_mean = mean)

slovenia_mean <- fit_hier$summary("rate_slovenia", mean)$mean

plot_df <- unit_summary %>%
  left_join(hier_est, by = "unit_id") %>%
  left_join(no_pool_est, by = "unit_id")

# Shrinkage plot: arrows point from Observed Rate -> Hierarchical Estimate
p <- ggplot(plot_df, aes(x = mean_pop / 1000)) +
  geom_hline(yintercept = slovenia_mean, linetype = "dashed", color = "red") +
  geom_segment(
    aes(xend = mean_pop / 1000, y = obs_rate, yend = hier_mean),
    arrow = arrow(length = unit(0.15, "cm")), alpha = 0.6
  ) +
  geom_point(aes(y = obs_rate, color = "Observed (No Pooling)"), size = 2) +
  geom_point(aes(y = hier_mean, color = "Hierarchical (Partial Pooling)"), size = 2) +
  scale_x_log10() +
  labs(
    x = "Mean Population (thousands, log scale)",
    y = "Deaths per 100,000 inhabitants",
    color = "Estimate"
  ) +
  theme_minimal()

ggsave("shrinkage_notitle.pdf", plot = p, width = 7, height = 3.7)

# 2. Caterpillar / Ranking Plot with 90% Credible Intervals
plot_df %>%
  mutate(unit = fct_reorder(unit, hier_mean)) %>%
  ggplot(aes(x = hier_mean, y = unit)) +
  geom_vline(xintercept = slovenia_mean, linetype = "dashed", color = "red") +
  geom_errorbarh(aes(xmin = q05, xmax = q95), height = 0, alpha = 0.6) +
  geom_point(aes(color = "Hierarchical"), size = 2) +
  geom_point(aes(x = obs_rate, color = "Observed"), shape = 1, size = 2) +
  labs(
    title = "Estimated Road Death Rates by Administrative Unit (2009–2024)",
    subtitle = "Points = posterior mean, bars = 90% credible intervals",
    x = "Deaths per 100,000 inhabitants",
    y = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 7))

# 3. Probability of Being the Most Dangerous
rate_draws <- fit_hier$draws("rate", format = "matrix")

# For each MCMC draw, find which unit has the highest rate
rank_mat <- t(apply(rate_draws, 1, function(x) rank(-x)))

prob_top <- tibble(
  unit = unit_summary$unit,
  prob_rank1 = colMeans(rank_mat == 1),
  prob_top5  = colMeans(rank_mat <= 5)
) %>%
  arrange(desc(prob_rank1))

head(prob_top, 10)

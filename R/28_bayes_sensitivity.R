library(dplyr); library(readr); library(tidyr); library(brms); library(posterior)

# ---- Data: identical to R/30 (means computed before dropping the lag row) ----
panel <- read_csv(file.path("data", "processed", "model_panel.csv"),
                  show_col_types = FALSE) |>
  mutate(covid = as.integer(date >= as.Date("2020-04-01") &
                              date <= as.Date("2021-10-01"))) |>
  tidyr::drop_na(log_delinquency, unemployment_l1, rate_l4, hpi_yoy_l1) |>
  group_by(province) |>
  mutate(unemp_mean   = mean(unemployment_l1),
         unemp_within = unemployment_l1 - unemp_mean,
         hpi_mean     = mean(hpi_yoy_l1),
         hpi_within   = hpi_yoy_l1 - hpi_mean) |>
  ungroup() |>
  mutate(qtr = factor(qtr))

panel_dyn <- panel |> arrange(province, date) |>
  group_by(province) |>
  mutate(log_delinq_l1 = lag(log_delinquency, 1)) |>
  ungroup() |>
  tidyr::drop_na(log_delinq_l1)

formula_dyn <- bf(
  log_delinquency ~ log_delinq_l1 + unemp_within + unemp_mean + hpi_within +
    hpi_mean + rate_l4 + covid + qtr + (1 + unemp_within | province)
)

# ---- Three prior settings ----
make_priors <- function(b_sd, lag_sd, sd_rate) {
  c(prior(normal(-1.2, 1), class = Intercept),
    set_prior(paste0("normal(0, ", b_sd, ")"), class = "b"),
    set_prior(paste0("normal(1, ", lag_sd, ")"), class = "b", coef = "log_delinq_l1"),
    set_prior(paste0("exponential(", sd_rate, ")"), class = "sd"),
    prior(exponential(2), class = sigma),
    prior(lkj(2), class = cor))
}
settings <- list(
  default = make_priors(0.3, 0.5,  2),   # reuses your saved fit
  tight   = make_priors(0.1, 0.25, 5),
  wide    = make_priors(1.0, 1.0,  1)
)
files <- c(default = "bayes_model_dyn", tight = "bayes_sens_tight", wide = "bayes_sens_wide")

fits <- lapply(names(settings), function(nm) {
  brm(formula_dyn, data = panel_dyn, prior = settings[[nm]],
      chains = 4, iter = 2000, warmup = 1000, cores = 4, seed = 123,
      control = list(adapt_delta = 0.95),
      file = file.path("outputs", files[[nm]]))
})
names(fits) <- names(settings)

# ---- Key quantities from each fit ----
summarise_fit <- function(fit, label) {
  d <- as_draws_df(fit)
  q <- list(
    "Persistence (lagged delinquency)"      = d$b_log_delinq_l1,
    "Short-run unemployment"                = d$b_unemp_within,
    "Short-run house prices"                = d$b_hpi_within,
    "Long-run unemployment"                 = d$b_unemp_within / (1 - d$b_log_delinq_l1),
    "Long-run house prices"                 = d$b_hpi_within   / (1 - d$b_log_delinq_l1),
    "Spread of province baselines (sd)"     = d$sd_province__Intercept,
    "Spread of unemployment slopes (sd)"    = d$sd_province__unemp_within
  )
  tibble(prior = label, quantity = names(q),
         lower  = sapply(q, quantile, probs = 0.025),
         median = sapply(q, quantile, probs = 0.5),
         upper  = sapply(q, quantile, probs = 0.975))
}
sens <- bind_rows(lapply(names(fits), function(nm) summarise_fit(fits[[nm]], nm)))
print(sens |> mutate(across(c(lower, median, upper), ~ round(.x, 3))), n = Inf)
write_csv(sens, file.path("outputs", "bayes_prior_sensitivity.csv"))

# ---- Divergent transitions in each fit (should be 0) ----
sapply(fits, function(f) sum(subset(nuts_params(f), Parameter == "divergent__")$Value))
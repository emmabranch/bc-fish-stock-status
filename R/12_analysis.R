# 12_analysis.R
# Data for the Analysis page (analysis.qmd). Uses the biomass-to-limit indicator
# (b_lrp) built by 06_harmonise_lrp.R. Three analyses:
#   1. Episodes below the limit reference point: how often each stock fell below,
#      how long it stayed there, and time to recovery (Kaplan-Meier).
#   2. Sensitivity analysis: how the results change if each limit reference
#      point is 10% or 20% lower or higher than the value used.
#   3. Recent trends: log-linear trend over each stock's latest 10 years, with
#      95% confidence intervals that allow for autocorrelation (Newey-West).
#
# Outputs (data/processed/):
#   analysis_episodes.csv, analysis_km.csv, analysis_lrp_sensitivity.csv,
#   analysis_trends.csv

source(here::here("R", "functions.R"))

db_dir     <- here("data", "processed")
timeseries <- read_csv(file.path(db_dir, "timeseries.csv"), show_col_types = FALSE)

b_lrp <- timeseries |>
  filter(metric == "b_lrp", !is.na(value)) |>
  arrange(stock_id, year)

# ---- 1. Episodes below the limit -----------------------------------------------
# An episode is a run of consecutive years below the limit (b_lrp < 1).
# It ends (recovery) in the first year back at or above the limit. An episode
# still running in the stock's last year is censored.
find_episodes <- function(d, multiplier = 1) {
  below <- d$value / multiplier < 1
  run   <- rle(below)
  ends  <- cumsum(run$lengths)
  starts <- ends - run$lengths + 1
  tibble(start_i = starts, end_i = ends, below = run$values) |>
    filter(below) |>
    transmute(
      start     = d$year[start_i],
      end       = d$year[end_i],
      duration  = end_i - start_i + 1,
      recovered = end_i < nrow(d)
    )
}

episodes <- b_lrp |>
  group_by(stock_id) |>
  group_modify(~ find_episodes(.x)) |>
  ungroup()

write_csv(episodes, file.path(db_dir, "analysis_episodes.csv"))

# Kaplan-Meier estimate of time to recovery, with Greenwood 95% intervals
# (log-log transformation, so the limits stay between 0 and 1)
km <- episodes |>
  group_by(duration) |>
  summarise(events = sum(recovered), censored = sum(!recovered), .groups = "drop") |>
  arrange(duration) |>
  mutate(at_risk = nrow(episodes) - lag(cumsum(events + censored), default = 0),
         surv    = cumprod(1 - events / at_risk),
         gw      = cumsum(if_else(at_risk > events, events / (at_risk * (at_risk - events)), 0)),
         loglog_se = sqrt(gw) / abs(log(surv)),
         lower   = if_else(surv > 0 & surv < 1, surv^exp( 1.96 * loglog_se), NA_real_),
         upper   = if_else(surv > 0 & surv < 1, surv^exp(-1.96 * loglog_se), NA_real_)) |>
  select(duration, at_risk, events, censored, surv, lower, upper)

write_csv(km, file.path(db_dir, "analysis_km.csv"))

# ---- 2. Sensitivity analysis of the limit reference points ---------------------
# A limit 20% higher means every value of b_lrp is divided by 1.2, and so on.
multipliers <- c(0.8, 0.9, 1, 1.1, 1.2)

lrp_sens <- map_dfr(multipliers, function(m) {
  b_lrp |>
    group_by(stock_id) |>
    summarise(
      years           = n(),
      years_below     = sum(value / m < 1),
      episodes        = nrow(find_episodes(pick(year, value), m)),
      latest_year     = max(year),
      latest_below    = last(value) / m < 1,
      .groups = "drop"
    ) |>
    mutate(multiplier = m)
})

write_csv(lrp_sens, file.path(db_dir, "analysis_lrp_sensitivity.csv"))

# ---- 3. Recent trends ----------------------------------------------------------
# Log-linear regression of b_lrp on year over the latest 10 years of each series.
# Standard errors use the Newey-West estimator (Bartlett kernel, lag 2) so that
# year-to-year autocorrelation does not make the intervals too narrow. Written
# out by hand so no extra packages are needed.
newey_west_slope <- function(x, y, lag = 2) {
  X   <- cbind(1, x)
  fit <- lm.fit(X, y)
  e   <- fit$residuals
  XtX_inv <- solve(crossprod(X))
  S <- crossprod(X * e)
  for (l in seq_len(lag)) {
    w <- 1 - l / (lag + 1)
    G <- crossprod(X[(l + 1):length(e), , drop = FALSE] * e[(l + 1):length(e)],
                   X[1:(length(e) - l), , drop = FALSE] * e[1:(length(e) - l)])
    S <- S + w * (G + t(G))
  }
  V <- XtX_inv %*% S %*% XtX_inv
  c(slope = unname(fit$coefficients[2]), se = sqrt(V[2, 2]))
}

trends <- b_lrp |>
  group_by(stock_id) |>
  filter(year > max(year) - 10) |>
  summarise(
    from  = min(year), to = max(year), n = n(),
    fit   = list(newey_west_slope(year - max(year), log(value))),
    .groups = "drop"
  ) |>
  mutate(
    slope = map_dbl(fit, "slope"), se = map_dbl(fit, "se"),
    pct_per_year = 100 * (exp(slope) - 1),
    lower        = 100 * (exp(slope - 1.96 * se) - 1),
    upper        = 100 * (exp(slope + 1.96 * se) - 1),
    direction    = case_when(lower > 0 ~ "Increasing",
                             upper < 0 ~ "Decreasing",
                             TRUE      ~ "No significant trend")
  ) |>
  select(-fit)

write_csv(trends, file.path(db_dir, "analysis_trends.csv"))

# ---- Console summary -----------------------------------------------------------
cat("\nEpisodes below the limit:", nrow(episodes),
    "(", sum(!episodes$recovered), "censored )\n")
cat("Median time to recovery (Kaplan-Meier):",
    min(km$duration[km$surv <= 0.5]), "years\n")
cat("\nSensitivity, all stocks combined:\n")
print(lrp_sens |> group_by(multiplier) |>
        summarise(years_below = sum(years_below), episodes = sum(episodes),
                  stocks_below_latest = sum(latest_below)))
cat("\nRecent trends (% per year, 95% CI):\n")
print(trends |> mutate(across(c(pct_per_year, lower, upper), ~ round(.x, 1))) |>
        select(stock_id, from, to, pct_per_year, lower, upper, direction))

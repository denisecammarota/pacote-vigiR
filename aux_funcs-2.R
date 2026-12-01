# =============================================================================
# Auxiliary functions - probabilistic epidemic bands for dengue
# Reimplementation of Freitas et al. (2025), Infect Dis Model 10:1479-1487
#
# Model (as in the paper):
#   cases ~ NegBin(mu, size)
#   log(mu) = a + f(week; cyclic RW2) + g(season; iid), PC priors pc.prec(3, 0.01)
#   season = EW<start> to EW<start-1> of next year (paper/dengue: start = 41)
#   week 1 = EW<start>, EW53 -> 52
# Bands: predictive percentiles 50 / 75 / 90 of 2000 Monte Carlo trajectories.
# =============================================================================

library(tidyverse)
library(lubridate)
library(INLA)

band_labels <- c("Below the median, typical",
                 "Moderately high, fairly typical",
                 "Fairly high, atypical",
                 "Exceptionally high, very atypical")

band_colours <- c("#4C9F70", "#E6C35C", "#E07B39", "#B5332E")


# ---- Season helpers ----------------------------------------------------------

# "2024-2025" style label of the season a date belongs to
season_label <- function(date, start = season_start_week) {
  ew <- epiweek(date); ey <- epiyear(date)
  ifelse(ew < start,
         paste(ey - 1, ey, sep = "-"),
         paste(ey, ey + 1, sep = "-"))
}

# Week of the season: 1 = EW41, ..., 52 = EW40 (EW53 treated as 52)
week_of_season <- function(date, start = season_start_week) {
  ew <- epiweek(date)
  ew[ew == 53] <- 52
  ifelse(ew >= start,
         ew - start + 1,
         52 - start + 1 + ew)
}

# Sunday starting MMWR epi week 1 of year y (week containing 4 January)
ew1_start <- function(y) {
  jan4 <- as.Date(paste0(y, "-01-04"))
  jan4 - (wday(jan4) - 1)          # wday: Sunday = 1
}

# Calendar dates (Sundays) of weeks 1..52 of a season "YYYY-YYYY"
season_dates <- function(season, start = season_start_week) {
  y0 <- as.numeric(substr(season, 1, 4))
  ew1_start(y0) + 7 * (start - 1) + 7 * (0:51)
}


# ---- Data ---------------------------------------------------------------------

# Builds `dat` for ONE region from a SINAN data frame that is already
# filtered (only the cases to count, only the region of interest).
# Needs only the onset date column DT_SIN_PRI.
#
# Output: tibble(date, region, epiweek, epiyear, cases, week, year)
#   date          = Sunday starting the MMWR epi week
#   epiweek/year  = MMWR epi week and epi year (lubridate)
#   week          = week of the SEASON (1 = EW<start>, used by the model)
#   year          = SEASON label "YYYY-YYYY" (used by the model)
sinan_to_dat <- function(df, region = "region", start = season_start_week) {
  
  weekly <- df |>
    mutate(DT_SIN_PRI = as.Date(DT_SIN_PRI),
           epiweek    = epiweek(DT_SIN_PRI),
           epiyear    = epiyear(DT_SIN_PRI),
           date       = ew1_start(epiyear) + 7 * (epiweek - 1)) |>   # MMWR Sunday
    count(date, name = "cases")
  
  # all weeks from the first season start onwards, weeks without cases = 0
  all_weeks   <- seq(min(weekly$date), max(weekly$date), by = "week")
  first_start <- all_weeks[epiweek(all_weeks) == start][1]
  
  tibble(date = all_weeks[all_weeks >= first_start]) |>
    left_join(weekly, by = "date") |>
    mutate(cases   = replace_na(cases, 0),
           region  = region,
           epiweek = epiweek(date),
           epiyear = epiyear(date),
           week    = week_of_season(date, start),
           year    = season_label(date, start)) |>
    select(date, region, epiweek, epiyear, cases, week, year)
}

# Observed weekly cases in a season, per region (+ TOTAL if > 1 region)
observed_season <- function(dat, season) {
  obs <- dat |>
    filter(year == season) |>
    group_by(region, week) |>
    summarise(cases = sum(cases), .groups = "drop")
  if (n_distinct(obs$region) < 2) return(obs)
  bind_rows(
    obs,
    obs |> group_by(week) |> summarise(cases = sum(cases)) |> mutate(region = "TOTAL")
  )
}


# ---- Model ----------------------------------------------------------------------

formula_bands <- cases ~ 1 +
  f(week, model = "rw2", constr = TRUE, cyclic = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(3, 0.01)))) +
  f(year, model = "iid", constr = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(3, 0.01))))

# Fits one region and returns M predictive trajectories for the target season
# Output: tibble(sample, week, values)
forecast_region <- function(df_region, target_season, M = 2000) {
  
  train <- df_region |>
    filter(year < target_season) |>          # only seasons before the target
    select(week, year, cases) |>
    mutate(target = FALSE)
  
  d <- bind_rows(
    train,
    tibble(week = 1:52, year = target_season, cases = NA_real_, target = TRUE)
  )
  idx <- which(d$target)
  
  fit <- inla(formula_bands, data = d, family = "nbinomial",
              control.predictor = list(link = 1, compute = TRUE),
              control.compute   = list(config = TRUE))
  
  post <- inla.posterior.sample(n = M, result = fit)
  
  map_dfr(seq_along(post), function(m) {
    s    <- post[[m]]
    lp   <- s$latent[grep("^Predictor:", rownames(s$latent))]   # linear predictor
    size <- s$hyperpar[grep("size", names(s$hyperpar))]         # NB size
    tibble(sample = m,
           week   = 1:52,
           values = rnbinom(52, mu = exp(lp[idx]), size = size))
  })
}

# Runs forecast_region for every region; adds TOTAL (sum within sample)
# only when there is more than one region
forecast_all <- function(dat, target_season, M = 2000) {
  samples <- map_dfr(unique(dat$region), function(r) {
    message("Fitting region ", r)
    forecast_region(filter(dat, region == r), target_season, M) |>
      mutate(region = r)
  })
  if (n_distinct(samples$region) < 2) return(samples)
  bind_rows(
    samples,
    samples |>
      group_by(sample, week) |>
      summarise(values = sum(values), .groups = "drop") |>
      mutate(region = "TOTAL")
  )
}


# ---- Bands ----------------------------------------------------------------------

# Weekly thresholds q50/q75/q90 per region (+ observed if available)
weekly_bands <- function(samples, target_season, observed = NULL,
                         start = season_start_week) {
  out <- samples |>
    group_by(region, week) |>
    summarise(q50 = quantile(values, 0.50),
              q75 = quantile(values, 0.75),
              q90 = quantile(values, 0.90),
              .groups = "drop") |>
    mutate(date = season_dates(target_season, start)[week])
  if (!is.null(observed))
    out <- left_join(out, observed, by = c("region", "week"))
  out
}

# Season-total thresholds and classification of the observed total
season_bands <- function(samples, observed = NULL) {
  out <- samples |>
    group_by(region, sample) |>
    summarise(total = sum(values), .groups = "drop") |>
    group_by(region) |>
    summarise(q50 = quantile(total, 0.50),
              q75 = quantile(total, 0.75),
              q90 = quantile(total, 0.90),
              .groups = "drop")
  if (is.null(observed)) return(out)
  
  # classification only meaningful when weeks_observed = 52
  out |>
    left_join(observed |>
                group_by(region) |>
                summarise(observed = sum(cases), weeks_observed = n_distinct(week)),
              by = "region") |>
    mutate(classification = case_when(
      is.na(observed) ~ NA_character_,
      observed <= q50 ~ band_labels[1],
      observed <= q75 ~ band_labels[2],
      observed <= q90 ~ band_labels[3],
      TRUE            ~ band_labels[4]
    ))
}


# ---- Plot ------------------------------------------------------------------------

plot_bands <- function(bands, reg, title = NULL) {
  b <- filter(bands, region == reg)
  has_obs <- "cases" %in% names(b)
  top <- max(c(b$q90, if (has_obs) b$cases), na.rm = TRUE) * 1.15   # paper uses Inf
  
  ribbons <- bind_rows(
    b |> transmute(date, band = band_labels[1], ymin = 0,   ymax = q50),
    b |> transmute(date, band = band_labels[2], ymin = q50, ymax = q75),
    b |> transmute(date, band = band_labels[3], ymin = q75, ymax = q90),
    b |> transmute(date, band = band_labels[4], ymin = q90, ymax = top)
  ) |>
    mutate(band = factor(band, levels = band_labels))
  
  p <- ggplot() +
    geom_ribbon(data = ribbons, aes(date, ymin = ymin, ymax = ymax, fill = band),
                alpha = 0.7) +
    scale_fill_manual(values = band_colours, name = "Probabilistic epidemic band") +
    scale_x_date(date_breaks = "1 month", date_labels = "%b", expand = c(0, 0)) +
    scale_y_continuous(labels = scales::comma) +
    labs(title = if (is.null(title)) reg else title, x = NULL, y = "Number of cases") +
    theme_bw(base_size = 14)
  
  if (has_obs)
    p <- p +
    geom_line(data = b, aes(date, cases, colour = "Observed cases"),
              linewidth = 0.6, na.rm = TRUE) +
    scale_colour_manual(values = "black", name = NULL)
  p
}
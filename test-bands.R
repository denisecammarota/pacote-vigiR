# =============================================================================
# Main script - probabilistic epidemic bands for dengue, one region
# Input: SINAN data frame (one row per notification) from process_agravo()
# =============================================================================

source("aux_funcs-2.R")


# ---- Settings ----------------------------------------------------------------
region_name   <- "Santos"
target_season <- "2025-2026"       # label of the season to forecast
start_week    <- 41                # first epi week of the season:
#   dengue 41 (paper) -> "2024-2025" = EW41/2024-EW40/2025
#   SARI e.g. 1 (calendar year) or the trough week
n_samples     <- 2000
out_dir       <- "output"
set.seed(123456)
dir.create(out_dir, showWarnings = FALSE)

# ---- Data ----------------------------------------------------------------------
#data <- load_data()
#data <- process_agravo(data)

dat <- sinan_to_dat(data, region = region_name, start = start_week)
write_csv(dat, file.path(out_dir, paste0("weekly_cases_", region_name, ".csv")))

# ---- Estimation ----------------------------------------------------------------
samples <- forecast_all(dat, target_season, M = n_samples)
write_csv(samples, file.path(out_dir,
                             paste0("samples_", region_name, "_", target_season, ".csv.gz")))

# ---- Bands ---------------------------------------------------------------------
# (to redo only this part later: reload the samples and skip the estimation)
# samples <- read_csv(file.path(out_dir,
#            paste0("samples_", region_name, "_", target_season, ".csv.gz")))

observed <- observed_season(dat, target_season)
bands    <- weekly_bands(samples, target_season, observed, start = start_week)
totals   <- season_bands(samples, observed)

write_csv(bands,  file.path(out_dir,
                            paste0("bands_weekly_", region_name, "_", target_season, ".csv")))
write_csv(totals, file.path(out_dir,
                            paste0("season_totals_", region_name, "_", target_season, ".csv")))
print(totals)

# ---- Plot ----------------------------------------------------------------------
p <- plot_bands(bands, region_name, title = paste(target_season, "-", region_name))
ggsave(file.path(out_dir, paste0("bands_", region_name, "_", target_season, ".png")),
       p, width = 10, height = 5, dpi = 300)
p


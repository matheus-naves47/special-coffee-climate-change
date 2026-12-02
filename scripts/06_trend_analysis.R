# 06 — Historical Climate Trend & Change-Point Analysis
# Applies Mann-Kendall trend and Pettitt change-point tests to annual BR-DWGD
# temperature (mean TMIN/TMAX) and precipitation (total PREC) series.

library(tidyverse)
library(arrow)
library(trend)
library(lubridate)
library(tictoc)

source("config.R")
source("R/trends.R")

ensure_dir(PATHS$trends)

# 1. Regional level (BSCA specialty coffee origin regions) ---------------------
tictoc::tic("Regional trend analysis")
df_dwgd_annual <- arrow::read_parquet(
  file.path(PATHS$br_dwgd_processed, "regional", "BR_DWGD_regions_daily.parquet")
) |>
  standardize_climate_columns() |>
  mutate(YEAR = year(DATE)) |>
  group_by(REGION, UF, UF_2, YEAR) |>
  summarise(
    TMIN = mean(TMIN, na.rm = TRUE),
    TMAX = mean(TMAX, na.rm = TRUE),
    PREC = sum(PREC, na.rm = TRUE),
    .groups = "drop"
  ) |>
  drop_na()

df_trends_regional <- compute_trends_by_group(
  df_annual  = df_dwgd_annual,
  group_cols = c("REGION", "UF", "UF_2"),
  vars       = c("TMIN", "TMAX", "PREC"),
  alpha      = CONFIG$alpha
)
tictoc::toc()

write_csv(df_trends_regional, file.path(PATHS$trends, "BR-DWGD_trends.csv"))

# 2. Municipal level within BSCA coffee regions (Parquet output) ---------------
muni_regions_dir <- file.path(PATHS$br_dwgd_processed, "municipal_regions")
if (dir.exists(muni_regions_dir)) {
  tictoc::tic("Municipal-regions trend analysis")
  df_muni_annual <- arrow::open_dataset(muni_regions_dir) |>
    collect() |>
    standardize_climate_columns() |>
    mutate(YEAR = year(DATE)) |>
    group_by(REGION, MUNICIPALITY, UF, UF_2, YEAR) |>
    summarise(
      TMIN = mean(TMIN, na.rm = TRUE),
      TMAX = mean(TMAX, na.rm = TRUE),
      PREC = sum(PREC, na.rm = TRUE),
      .groups = "drop"
    ) |>
    drop_na()

  df_trends_muni <- compute_trends_by_group(
    df_annual  = df_muni_annual,
    group_cols = c("REGION", "MUNICIPALITY", "UF", "UF_2"),
    vars       = c("TMIN", "TMAX", "PREC"),
    alpha      = CONFIG$alpha
  )
  tictoc::toc()

  arrow::write_parquet(
    df_trends_muni,
    file.path(PATHS$trends, "BR-DWGD_trends_municipal_regions.parquet")
  )
}

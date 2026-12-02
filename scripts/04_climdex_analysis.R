# 04 — ETCCDI Climdex Climate Extremes Analysis
# Computes yearly Climdex indices (1961–2014) for BR-DWGD observations and
# CMIP6 historical models across BSCA coffee origin regions.

library(tidyverse)
library(arrow)
library(climdex.pcic)
library(PCICt)
library(parallel)
library(tictoc)

source("config.R")
source("R/climdex.R")

ensure_dir(PATHS$climdex)

# 1. Observed data (BR-DWGD, aligned to CMIP6 historical period <= 2014) -------
tictoc::tic("Climdex — BR-DWGD")
df_dwgd <- arrow::read_parquet(
  file.path(PATHS$br_dwgd_processed, "regional", "BR_DWGD_regions_daily.parquet")
) |>
  standardize_climate_columns() |>
  filter(year(DATE) <= max(CONFIG$years_cmip6))

df_climdex_dwgd <- compute_climdex_by_region(
  df_model   = df_dwgd,
  model_name = "BR-DWGD",
  calendar   = "gregorian",
  prec_only  = FALSE,
  ncores     = CONFIG$ncores
)
tictoc::toc()

write_csv(
  df_climdex_dwgd,
  file.path(PATHS$climdex, "BR-DWGD_climdex_indices.csv")
)

# 2. Simulated data (CMIP6 models) ---------------------------------------------
tictoc::tic("Climdex — CMIP6")
cmip6_regional_dir <- file.path(PATHS$cmip6_processed, "regional")

df_climdex_cmip6 <- lapply(CONFIG$cmip6_models, function(model) {
  pq_file <- file.path(cmip6_regional_dir, sprintf("%s_regions_daily.parquet", model))
  if (!file.exists(pq_file)) {
    warning("Missing CMIP6 regional Parquet for model: ", model)
    return(NULL)
  }

  message("Computing Climdex indices for: ", model)
  df_mod <- arrow::read_parquet(pq_file) |> standardize_climate_columns()

  compute_climdex_by_region(
    df_model   = df_mod,
    model_name = model,
    calendar   = unname(CONFIG$cmip6_calendars[[model]]),
    prec_only  = model %in% CONFIG$cmip6_prec_only_models,
    ncores     = CONFIG$ncores
  )
}) |> bind_rows()
tictoc::toc()

write_csv(
  df_climdex_cmip6,
  file.path(PATHS$climdex, "CMIP6_climdex_indices.csv")
)

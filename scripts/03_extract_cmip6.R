# 03 — CMIP6 Historical Daily Climate Data Extraction
# Extracts daily historical CMIP6 simulations (1961–2014) across all models
# for BSCA coffee origin regions (regional and municipal levels) into Parquet.

library(tidyverse)
library(terra)
library(exactextractr)
library(sf)
library(arrow)
library(parallel)
library(tictoc)

source("config.R")
source("R/extract_br_dwgd.R") # as_sf_polygons(), align_polygons_crs()
source("R/extract_cmip6.R")

years <- CONFIG$years_cmip6

if (!dir.exists(PATHS$cmip6_raw)) {
  stop(
    "CMIP6 raw directory not found: ", PATHS$cmip6_raw,
    "\nSet CMIP6_RAW_DIR in .env or your environment before running this script.",
    call. = FALSE
  )
}

models <- intersect(
  CONFIG$cmip6_models,
  list.dirs(PATHS$cmip6_raw, full.names = FALSE, recursive = FALSE)
)

regions_agg <- read_rds(file.path(PATHS$geodata, "origin_regions_geodata_agg.rds")) |>
  as_sf_polygons() |>
  select(bsca_region, name_state, abbrev_state, geometry) |>
  mutate(
    name_state   = tidyr::replace_na(name_state, "Espírito Santo"),
    abbrev_state = tidyr::replace_na(abbrev_state, "ES")
  )

regions_muni <- read_rds(file.path(PATHS$geodata, "origin_regions_geodata.rds")) |>
  as_sf_polygons() |>
  select(bsca_region, name_muni, name_state, abbrev_state, geometry)

regional_out_dir <- ensure_dir(file.path(PATHS$cmip6_processed, "regional"))
municipal_out_dir <- ensure_dir(file.path(PATHS$cmip6_processed, "municipal"))

# 1. Regional level (one Parquet per model) ------------------------------------
tictoc::tic("CMIP6 regional extraction")
for (i in seq_along(models)) {
  model <- models[[i]]
  df_model <- mclapply_progress(
    years,
    extract_cmip6_year,
    polygons = regions_agg,
    raw_dir  = PATHS$cmip6_raw,
    model    = model,
    level    = "regional",
    mc.cores = CONFIG$ncores_extract,
    label    = sprintf("CMIP6 regional [%d/%d] %s", i, length(models), model)
  ) |> bind_rows()

  arrow::write_parquet(
    df_model,
    file.path(regional_out_dir, sprintf("%s_regions_daily.parquet", model))
  )

  rm(df_model)
  gc()
}
tictoc::toc()

# 2. Municipal level within BSCA regions (yearly Parquets per model) -----------
tictoc::tic("CMIP6 municipal extraction")
for (i in seq_along(models)) {
  model <- models[[i]]
  mclapply_progress(
    years,
    extract_cmip6_year,
    polygons   = regions_muni,
    raw_dir    = PATHS$cmip6_raw,
    model      = model,
    level      = "municipal",
    output_dir = municipal_out_dir,
    mc.cores   = CONFIG$ncores_extract,
    label      = sprintf("CMIP6 municipal [%d/%d] %s", i, length(models), model)
  )
  gc()
}
tictoc::toc()

# 02 — BR-DWGD Daily Climate Data Extraction
# Extracts daily BR-DWGD variables (1961–2024) for BSCA coffee origin regions
# (aggregated and municipal levels) and stores outputs in Apache Parquet format.

library(tidyverse)
library(terra)
library(exactextractr)
library(sf)
library(arrow)
library(parallel)
library(tictoc)

source("config.R")
source("R/extract_br_dwgd.R")

years <- CONFIG$years_br_dwgd

# Align polygon CRS once to the BR-DWGD NetCDF grid (WGS 84 / CRS84) so
# exact_extract does not reproject all vertices on every variable and year.
ref_nc <- file.path(
  PATHS$br_dwgd_raw,
  CONFIG$br_dwgd_vars[[1]],
  sprintf("%s_BR-DWGD_%d.nc", CONFIG$br_dwgd_vars[[1]], years[[1]])
)
grid_crs <- if (file.exists(ref_nc)) sf::st_crs(terra::rast(ref_nc)) else sf::st_crs(4326)

# Load prepared study polygons
regions_agg <- read_rds(file.path(PATHS$geodata, "origin_regions_geodata_agg.rds")) |>
  align_polygons_crs(grid_crs) |>
  select(bsca_region, abbrev_state, name_state, geometry)

regions_muni <- read_rds(file.path(PATHS$geodata, "origin_regions_geodata.rds")) |>
  align_polygons_crs(grid_crs) |>
  select(bsca_region, name_muni, abbrev_state, name_state, geometry)

# 1. Regional level (single consolidated Parquet) ------------------------------
tictoc::tic("BR-DWGD regional extraction")
df_regional <- mclapply_progress(
  years,
  extract_br_dwgd_year,
  polygons = regions_agg,
  raw_dir  = PATHS$br_dwgd_raw,
  level    = "regional",
  mc.cores = CONFIG$ncores_extract,
  label    = sprintf("BR-DWGD regional (%d-%d)", min(years), max(years))
) |> bind_rows()
tictoc::toc()

regional_dir <- ensure_dir(file.path(PATHS$br_dwgd_processed, "regional"))
arrow::write_parquet(
  df_regional,
  file.path(regional_dir, "BR_DWGD_regions_daily.parquet")
)
rm(df_regional)
gc()

# 2. Municipal level within BSCA coffee regions (yearly Parquets) --------------
tictoc::tic("BR-DWGD municipal-regions extraction")
muni_regions_dir <- ensure_dir(file.path(PATHS$br_dwgd_processed, "municipal_regions"))

mclapply_progress(
  years,
  extract_br_dwgd_year,
  polygons   = regions_muni,
  raw_dir    = PATHS$br_dwgd_raw,
  level      = "municipal_regions",
  output_dir = muni_regions_dir,
  mc.cores   = CONFIG$ncores_extract,
  label      = sprintf("BR-DWGD municipal (%d-%d)", min(years), max(years))
)
tictoc::toc()

# Optional: Nationwide municipal extraction (all ~5,570 Brazilian municipalities)
# Uncomment if generating a nationwide Parquet dataset for downstream SQL/analytics:
#
# municipal_br <- geobr::read_municipality(year = 2024) |>
#   align_polygons_crs(grid_crs)
# muni_br_dir <- ensure_dir(file.path(PATHS$br_dwgd_processed, "municipal_brazil"))
# mclapply_progress(
#   years,
#   extract_br_dwgd_year,
#   polygons   = municipal_br,
#   raw_dir    = PATHS$br_dwgd_raw,
#   level      = "municipal",
#   output_dir = muni_br_dir,
#   mc.cores   = CONFIG$ncores_extract,
#   label      = sprintf("BR-DWGD Brazil municipal (%d-%d)", min(years), max(years))
# )

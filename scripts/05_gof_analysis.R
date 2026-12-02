# 05 — Goodness-of-Fit (GoF) & Climdex KGE Evaluation
# Evaluates CMIP6 historical daily simulations and Climdex indices against
# observed BR-DWGD data across BSCA coffee origin regions.

library(tidyverse)
library(arrow)
library(hydroGOF)
library(parallel)
library(tictoc)

source("config.R")
source("R/gof.R")

ensure_dir(PATHS$gof)
ensure_dir(PATHS$climdex)

remapping <- CONFIG$remapping

# 1. Daily series Goodness-of-Fit (per region and overall per model) -----------
tictoc::tic("Daily GoF evaluation")
df_dwgd <- arrow::read_parquet(
  file.path(PATHS$br_dwgd_processed, "regional", "BR_DWGD_regions_daily.parquet")
) |>
  standardize_climate_columns() |>
  filter(year(DATE) <= max(CONFIG$years_cmip6))

cmip6_regional_dir <- file.path(PATHS$cmip6_processed, "regional")

gof_region_list <- list()
gof_model_list <- list()

for (model in CONFIG$cmip6_models) {
  pq_file <- file.path(cmip6_regional_dir, sprintf("%s_regions_daily.parquet", model))
  if (!file.exists(pq_file)) {
    warning("Skipping missing model Parquet: ", pq_file)
    next
  }

  message("Evaluating GoF for: ", model)
  df_sim <- arrow::read_parquet(pq_file) |> standardize_climate_columns()

  gof_region_list[[model]] <- compute_gof_by_region(
    df_sim    = df_sim,
    df_obs    = df_dwgd,
    model     = model,
    remapping = remapping
  )

  gof_model_list[[model]] <- compute_gof_by_model(
    df_sim    = df_sim,
    df_obs    = df_dwgd,
    model     = model,
    remapping = remapping
  )
}

df_cmip6_gof_region <- bind_rows(gof_region_list)
df_cmip6_gof_model <- bind_rows(gof_model_list)
tictoc::toc()

write_csv(df_cmip6_gof_region, file.path(PATHS$gof, "CMIP6_gof_region.csv"))
write_csv(df_cmip6_gof_model, file.path(PATHS$gof, "CMIP6_gof_model.csv"))

# 2. Climdex KGE evaluation ----------------------------------------------------
tictoc::tic("Climdex KGE evaluation")
df_climdex_dwgd <- read_csv(
  file.path(PATHS$climdex, "BR-DWGD_climdex_indices.csv"),
  show_col_types = FALSE
)
df_climdex_cmip6 <- read_csv(
  file.path(PATHS$climdex, "CMIP6_climdex_indices.csv"),
  show_col_types = FALSE
)

meta_cols <- c("MODEL", "REGION", "YEAR", "REMAPPING")
climdex_indices <- setdiff(names(df_climdex_cmip6), meta_cols)

df_climdex_kge <- compute_climdex_kge(
  df_climdex_sim = df_climdex_cmip6,
  df_climdex_obs = df_climdex_dwgd,
  indices        = climdex_indices,
  remapping      = str_to_title(remapping)
)
tictoc::toc()

write_csv(df_climdex_kge, file.path(PATHS$climdex, "CMIP6_climdex_kge.csv"))

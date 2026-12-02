# 07 — Visualizations (Taylor Diagrams & Portrait Plots)
# Generates publication-ready EPS figures comparing CMIP6 models against BR-DWGD.

library(tidyverse)
library(arrow)
library(plotrix)
library(ggsci)
library(RColorBrewer)

source("config.R")
source("R/plotting.R")

ensure_dir(PATHS$plots)

remapping <- CONFIG$remapping
models <- CONFIG$cmip6_models
pal <- ggsci::pal_d3(palette = "category20b", alpha = 1)(length(models))

# 1. Taylor Diagrams (TMIN, TMAX, PREC) ----------------------------------------
rename_vars_with_suffix <- function(df, suffix) {
  df <- standardize_climate_columns(df)
  val_cols <- intersect(c("TMIN", "TMAX", "PREC"), names(df))
  df |>
    select(REGION, UF, UF_2, DATE, all_of(val_cols)) |>
    rename_with(~ paste0(.x, "_", suffix), all_of(val_cols))
}

df_dwgd <- arrow::read_parquet(
  file.path(PATHS$br_dwgd_processed, "regional", "BR_DWGD_regions_daily.parquet")
) |>
  standardize_climate_columns() |>
  filter(year(DATE) <= max(CONFIG$years_cmip6)) |>
  rename_vars_with_suffix("DWGD")

cmip6_regional_dir <- file.path(PATHS$cmip6_processed, "regional")
model_dfs <- lapply(models, function(mod) {
  pq_file <- file.path(cmip6_regional_dir, sprintf("%s_regions_daily.parquet", mod))
  if (!file.exists(pq_file)) return(NULL)
  suffix <- str_replace_all(mod, "-", "_")
  arrow::read_parquet(pq_file) |> rename_vars_with_suffix(suffix)
}) |> compact()

taylor_data <- reduce(
  c(list(df_dwgd), model_dfs),
  inner_join,
  by = c("REGION", "UF", "UF_2", "DATE")
)

for (var_prefix in c("TMIN", "TMAX", "PREC")) {
  out_eps <- file.path(
    PATHS$plots,
    sprintf("taylor_diagram_%s_%s.eps", tolower(var_prefix), remapping)
  )
  plot_taylor_diagram(
    data        = taylor_data,
    var_prefix  = var_prefix,
    models      = models,
    palette     = pal,
    output_file = out_eps
  )
}

rm(taylor_data, df_dwgd, model_dfs)
gc()

# 2. GoF Portrait Plots (Mean Bias & MAE) --------------------------------------
gof_data <- read_csv(file.path(PATHS$gof, "CMIP6_gof_region.csv"), show_col_types = FALSE) |>
  left_join(BR_MACROREGIONS, by = "UF_2") |>
  relocate(MACROREGION, .before = REGION) |>
  arrange(MACROREGION, UF_2, REGION) |>
  mutate(
    REGION   = factor(REGION, levels = unique(REGION[order(MACROREGION, REGION, decreasing = TRUE)])),
    MODEL    = factor(MODEL, levels = sort(unique(MODEL))),
    VARIABLE = factor(VARIABLE, levels = c("TMIN", "TMAX", "PREC"))
  )

p_me <- plot_gof_portrait(
  df_gof       = gof_data,
  metric       = "ME",
  title        = "Mean Bias (ME)",
  palette_name = "RdGy",
  n_colors     = 11
)
ggsave(
  filename = file.path(PATHS$plots, sprintf("mean_bias_%s.eps", remapping)),
  plot     = p_me,
  device   = "eps",
  width    = 8,
  height   = 7,
  units    = "in",
  dpi      = 600
)

p_mae <- plot_gof_portrait(
  df_gof       = gof_data,
  metric       = "MAE",
  title        = "Mean Absolute Error (MAE)",
  palette_name = "Greens",
  n_colors     = 9
)
ggsave(
  filename = file.path(PATHS$plots, sprintf("mae_%s.eps", remapping)),
  plot     = p_mae,
  device   = "eps",
  width    = 8,
  height   = 7,
  units    = "in",
  dpi      = 600
)

# 3. Climdex KGE Portrait Plots ------------------------------------------------
region_uf_lookup <- gof_data |>
  distinct(REGION, UF_2) |>
  mutate(REGION = as.character(REGION))

kge_data <- read_csv(file.path(PATHS$climdex, "CMIP6_climdex_kge.csv"), show_col_types = FALSE) |>
  left_join(region_uf_lookup, by = "REGION") |>
  left_join(BR_MACROREGIONS, by = "UF_2") |>
  relocate(MACROREGION, UF_2, .before = REGION) |>
  arrange(MACROREGION, UF_2, REGION) |>
  mutate(
    REGION = factor(REGION, levels = unique(REGION[order(MACROREGION, REGION, decreasing = TRUE)])),
    MODEL  = factor(MODEL, levels = sort(unique(MODEL))),
    INDEX  = factor(INDEX, levels = unique(INDEX))
  )

remappings_available <- unique(tolower(kge_data$REMAPPING))

save_kge_suite <- function(df_kge, suffix_tag = "") {
  for (remap in remappings_available) {
    subtitle <- if (remap == "conservative") {
      "1st Order Conservative Remapping"
    } else {
      "Bilinear Interpolation Remapping"
    }

    df_sub <- filter(df_kge, tolower(REMAPPING) == remap)

    p_temp <- plot_climdex_kge_portrait(
      df_kge   = df_sub,
      indices  = CONFIG$temp_climdex_indices,
      title    = "KGE Index for Temperature Indices",
      subtitle = subtitle
    )
    ggsave(
      filename = file.path(PATHS$plots, sprintf("kge_temps_climdex%s_%s.eps", suffix_tag, remap)),
      plot     = p_temp,
      device   = "eps",
      width    = 16,
      height   = 9,
      units    = "in",
      dpi      = 600
    )

    p_prec <- plot_climdex_kge_portrait(
      df_kge   = df_sub,
      indices  = CONFIG$prec_climdex_indices,
      title    = "KGE Index for Precipitation Indices",
      subtitle = subtitle
    )
    ggsave(
      filename = file.path(PATHS$plots, sprintf("kge_prec_climdex%s_%s.eps", suffix_tag, remap)),
      plot     = p_prec,
      device   = "eps",
      width    = 16,
      height   = 9,
      units    = "in",
      dpi      = 600
    )
  }
}

# All models
save_kge_suite(kge_data, suffix_tag = "")

# Subset: HadGEM3-GC31-MM vs Multi-Model Ensemble
kge_data |>
  filter(MODEL %in% c("HadGEM3-GC31-MM", "MM-ENSEMBLE")) |>
  save_kge_suite(suffix_tag = "_HadMM")

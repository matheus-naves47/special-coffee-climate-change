# BR-DWGD Gridded Climate Data Extraction Helpers
# Spatial aggregation uses area-weighted mean (`fun = "mean"`) for all variables,
# including precipitation (mm/day is depth per unit area; spatial sum would scale
# precipitation artificially with polygon area).

as_sf_polygons <- function(polygons) {
  if (inherits(polygons, "PackedSpatVector")) {
    polygons <- terra::unwrap(polygons)
  }
  if (inherits(polygons, "SpatVector")) {
    polygons <- sf::st_as_sf(polygons)
  }
  polygons
}

BR_DWGD_VAR_TO_COL <- c(
  ETo  = "ETO",
  pr   = "PREC",
  RH   = "RH",
  Rs   = "RS",
  Tmax = "TMAX",
  Tmin = "TMIN",
  u2   = "U2"
)

extract_br_dwgd_var <- function(var_name, year, polygons, raw_dir) {
  nc_file <- file.path(raw_dir, var_name, sprintf("%s_BR-DWGD_%d.nc", var_name, year))
  if (!file.exists(nc_file)) {
    stop("BR-DWGD NetCDF file not found: ", nc_file, call. = FALSE)
  }

  rst <- terra::rast(nc_file)
  names(rst) <- as.character(terra::time(rst))

  meta_names <- names(sf::st_drop_geometry(polygons))
  extracted <- exactextractr::exact_extract(
    rst,
    polygons,
    fun = "mean",
    append_cols = meta_names,
    progress = FALSE
  )

  col_name <- unname(BR_DWGD_VAR_TO_COL[[var_name]])
  n_meta <- length(meta_names)

  extracted |>
    tidyr::pivot_longer(
      cols = -seq_len(n_meta),
      names_to = "DATE",
      values_to = col_name
    ) |>
    dplyr::mutate(
      DATE = stringr::str_remove(DATE, "^mean\\."),
      DATE = lubridate::as_date(DATE)
    )
}

extract_br_dwgd_year <- function(year,
                                 polygons,
                                 raw_dir,
                                 level = c("regional", "municipal_regions", "municipal"),
                                 vars = names(BR_DWGD_VAR_TO_COL),
                                 output_dir = NULL) {
  level <- match.arg(level)
  polygons <- as_sf_polygons(polygons)

  var_tables <- lapply(vars, function(v) {
    extract_br_dwgd_var(v, year = year, polygons = polygons, raw_dir = raw_dir)
  })
  names(var_tables) <- vars

  base_df <- var_tables[[1]]
  meta_cols <- switch(
    level,
    regional = tibble::tibble(
      REGION = base_df$bsca_region,
      UF     = base_df$name_state,
      UF_2   = base_df$abbrev_state,
      DATE   = base_df$DATE
    ),
    municipal_regions = tibble::tibble(
      MUNICIPALITY = base_df$name_muni,
      REGION       = base_df$bsca_region,
      UF           = base_df$name_state,
      UF_2         = base_df$abbrev_state,
      DATE         = base_df$DATE
    ),
    municipal = tibble::tibble(
      MUNICIPALITY      = base_df$name_muni,
      MUNICIPALITY_CODE = base_df$code_muni,
      UF                = base_df$name_state,
      UF_2              = base_df$abbrev_state,
      DATE              = base_df$DATE
    )
  )

  value_cols <- lapply(vars, function(v) {
    col_name <- unname(BR_DWGD_VAR_TO_COL[[v]])
    var_tables[[v]][[col_name]]
  })
  names(value_cols) <- unname(BR_DWGD_VAR_TO_COL[vars])

  df_year <- dplyr::bind_cols(meta_cols, tibble::as_tibble(value_cols))

  if (!is.null(output_dir)) {
    ensure_dir(output_dir)
    out_file <- file.path(
      output_dir,
      sprintf("BR_DWGD_%d_%s_daily.parquet", year, level)
    )
    arrow::write_parquet(df_year, out_file)
    return(invisible(out_file))
  }

  df_year
}

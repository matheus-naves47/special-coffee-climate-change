# CMIP6 Gridded Climate Data Extraction Helpers
# Uses area-weighted mean (`fun = "mean"`) for spatial aggregation across polygons.
# Converts Kelvin -> Celsius for tasmin/tasmax and kg m-2 s-1 -> mm/day for pr.

extract_cmip6_var <- function(var_name, year, polygons, raw_dir, model) {
  nc_file <- file.path(
    raw_dir,
    model,
    "historical",
    var_name,
    sprintf("%s_day_%s_%d.nc", var_name, model, year)
  )
  if (!file.exists(nc_file)) {
    stop("CMIP6 NetCDF file not found: ", nc_file, call. = FALSE)
  }

  rst <- terra::rast(nc_file)
  timestamps <- as.character(terra::time(rst))
  meta_names <- names(sf::st_drop_geometry(polygons))
  n_meta <- length(meta_names)

  # HadGEM3-GC31-MM uses a 360-day calendar whose raw timestamps can collide
  # when assigned directly to raster layer names before extraction.
  if (model == "HadGEM3-GC31-MM") {
    extracted <- exactextractr::exact_extract(
      rst,
      polygons,
      fun = "mean",
      append_cols = meta_names,
      progress = FALSE
    )
    names(extracted)[(n_meta + 1):ncol(extracted)] <- timestamps
  } else {
    names(rst) <- timestamps
    extracted <- exactextractr::exact_extract(
      rst,
      polygons,
      fun = "mean",
      append_cols = meta_names,
      progress = FALSE
    )
  }

  col_name <- switch(
    var_name,
    tasmin = "TMIN",
    tasmax = "TMAX",
    pr     = "PREC",
    stop("Unsupported CMIP6 variable: ", var_name, call. = FALSE)
  )

  df <- extracted |>
    tidyr::pivot_longer(
      cols = -seq_len(n_meta),
      names_to = "DATE",
      values_to = col_name
    ) |>
    dplyr::mutate(
      DATE = stringr::str_remove(DATE, "^mean\\."),
      DATE = lubridate::as_date(DATE)
    )

  if (col_name %in% c("TMIN", "TMAX")) {
    df[[col_name]] <- df[[col_name]] - 273.15
  } else if (col_name == "PREC") {
    df[[col_name]] <- df[[col_name]] * 86400
  }

  df
}

extract_cmip6_year <- function(year,
                               polygons,
                               raw_dir,
                               model,
                               level = c("regional", "municipal"),
                               prec_only_models = CONFIG$cmip6_prec_only_models,
                               output_dir = NULL) {
  level <- match.arg(level)
  polygons <- as_sf_polygons(polygons)

  vars <- if (model %in% prec_only_models) {
    c("pr")
  } else {
    c("tasmin", "tasmax", "pr")
  }

  var_tables <- lapply(vars, function(v) {
    extract_cmip6_var(v, year = year, polygons = polygons, raw_dir = raw_dir, model = model)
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
    municipal = tibble::tibble(
      REGION       = base_df$bsca_region,
      MUNICIPALITY = base_df$name_muni,
      UF           = base_df$name_state,
      UF_2         = base_df$abbrev_state,
      DATE         = base_df$DATE
    )
  )

  col_map <- c(tasmin = "TMIN", tasmax = "TMAX", pr = "PREC")
  value_cols <- lapply(vars, function(v) var_tables[[v]][[col_map[[v]]]])
  names(value_cols) <- unname(col_map[vars])

  df_year <- dplyr::bind_cols(meta_cols, tibble::as_tibble(value_cols))

  if (!is.null(output_dir)) {
    model_dir <- file.path(output_dir, model)
    ensure_dir(model_dir)
    out_file <- file.path(
      model_dir,
      sprintf("%s_%d_regions_municipal_daily.parquet", model, year)
    )
    arrow::write_parquet(df_year, out_file)
    return(invisible(out_file))
  }

  df_year
}

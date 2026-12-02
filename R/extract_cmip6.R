# CMIP6 Gridded Climate Data Extraction Helpers
# Uses area-weighted mean (`fun = "mean"`) for spatial aggregation across polygons.
# Converts Kelvin -> Celsius for tasmin/tasmax and kg m-2 s-1 -> mm/day for pr.

extract_cmip6_var <- function(var_name,
                              year,
                              polygons,
                              raw_dir,
                              model,
                              max_cells_in_memory = 1e8) {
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
  # Read timestamps directly without assigning to names(rst), avoiding layer-name
  # collisions on 360-day calendars (e.g., HadGEM3-GC31-MM).
  dates <- lubridate::as_date(as.character(terra::time(rst)))
  polygons <- align_polygons_crs(polygons, sf::st_crs(rst))

  extracted <- exactextractr::exact_extract(
    rst,
    polygons,
    fun = "mean",
    force_df = TRUE,
    progress = FALSE,
    max_cells_in_memory = max_cells_in_memory
  )

  vals <- as.vector(t(as.matrix(extracted)))

  col_name <- switch(
    var_name,
    tasmin = "TMIN",
    tasmax = "TMAX",
    pr     = "PREC",
    stop("Unsupported CMIP6 variable: ", var_name, call. = FALSE)
  )

  if (col_name %in% c("TMIN", "TMAX")) {
    vals <- vals - 273.15
  } else if (col_name == "PREC") {
    vals <- vals * 86400
  }

  list(dates = dates, values = vals)
}

extract_cmip6_year <- function(year,
                               polygons,
                               raw_dir,
                               model,
                               level = c("regional", "municipal"),
                               prec_only_models = CONFIG$cmip6_prec_only_models,
                               output_dir = NULL,
                               max_cells_in_memory = 1e8) {
  level <- match.arg(level)
  polygons <- as_sf_polygons(polygons)

  vars <- if (model %in% prec_only_models) {
    c("pr")
  } else {
    c("tasmin", "tasmax", "pr")
  }

  first_nc <- file.path(
    raw_dir,
    model,
    "historical",
    vars[[1]],
    sprintf("%s_day_%s_%d.nc", vars[[1]], model, year)
  )
  if (file.exists(first_nc)) {
    polygons <- align_polygons_crs(polygons, sf::st_crs(terra::rast(first_nc)))
  }

  meta <- sf::st_drop_geometry(polygons)
  n_poly <- nrow(meta)

  col_map <- c(tasmin = "TMIN", tasmax = "TMAX", pr = "PREC")
  base_dates <- NULL
  value_cols <- vector("list", length(vars))
  names(value_cols) <- unname(col_map[vars])

  for (v in vars) {
    res <- extract_cmip6_var(
      v,
      year = year,
      polygons = polygons,
      raw_dir = raw_dir,
      model = model,
      max_cells_in_memory = max_cells_in_memory
    )
    if (is.null(base_dates)) {
      base_dates <- res$dates
    } else if (!identical(res$dates, base_dates)) {
      stop(
        sprintf("Date mismatch in CMIP6 variable '%s' (%s, %d).", v, model, year),
        call. = FALSE
      )
    }
    value_cols[[col_map[[v]]]] <- res$values
  }

  n_days <- length(base_dates)
  meta_cols <- switch(
    level,
    regional = tibble::tibble(
      REGION = rep(meta$bsca_region, each = n_days),
      UF     = rep(meta$name_state, each = n_days),
      UF_2   = rep(meta$abbrev_state, each = n_days),
      DATE   = rep(base_dates, times = n_poly)
    ),
    municipal = tibble::tibble(
      REGION       = rep(meta$bsca_region, each = n_days),
      MUNICIPALITY = rep(meta$name_muni, each = n_days),
      UF           = rep(meta$name_state, each = n_days),
      UF_2         = rep(meta$abbrev_state, each = n_days),
      DATE         = rep(base_dates, times = n_poly)
    )
  )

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

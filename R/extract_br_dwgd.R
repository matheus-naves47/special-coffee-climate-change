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

align_polygons_crs <- function(polygons, target_crs) {
  polygons <- as_sf_polygons(polygons)
  if (!is.na(target_crs) && !is.na(sf::st_crs(polygons)) && sf::st_crs(polygons) != target_crs) {
    polygons <- sf::st_transform(polygons, target_crs)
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

# Each annual BR-DWGD NetCDF (~393 x 391 x 366 = ~56.2M cells) stores an entire
# spatial band per HDF5 chunk. Exceeding exactextractr's default 3e7 cell limit
# triggers per-polygon sub-window reads (~17x slower for 1,421 municipalities).
# Setting max_cells_in_memory = 1e8 reads each file in a single pass (~2s/var).
extract_br_dwgd_var <- function(var_name,
                                year,
                                polygons,
                                raw_dir,
                                max_cells_in_memory = 1e8) {
  nc_file <- file.path(raw_dir, var_name, sprintf("%s_BR-DWGD_%d.nc", var_name, year))
  if (!file.exists(nc_file)) {
    stop("BR-DWGD NetCDF file not found: ", nc_file, call. = FALSE)
  }

  rst <- terra::rast(nc_file)
  dates <- lubridate::as_date(terra::time(rst))
  polygons <- align_polygons_crs(polygons, sf::st_crs(rst))

  extracted <- exactextractr::exact_extract(
    rst,
    polygons,
    fun = "mean",
    force_df = TRUE,
    progress = FALSE,
    max_cells_in_memory = max_cells_in_memory
  )

  # Flatten row-major (polygon-major) to match pivot_longer ordering without
  # duplicating metadata or re-parsing dates per row across all 7 variables.
  list(
    dates  = dates,
    values = as.vector(t(as.matrix(extracted)))
  )
}

extract_br_dwgd_year <- function(year,
                                 polygons,
                                 raw_dir,
                                 level = c("regional", "municipal_regions", "municipal"),
                                 vars = names(BR_DWGD_VAR_TO_COL),
                                 output_dir = NULL,
                                 max_cells_in_memory = 1e8) {
  level <- match.arg(level)
  polygons <- as_sf_polygons(polygons)

  # Align CRS once against the first variable's raster to avoid repeating
  # coordinate transforms across all 7 variables when called standalone.
  first_nc <- file.path(raw_dir, vars[[1]], sprintf("%s_BR-DWGD_%d.nc", vars[[1]], year))
  if (file.exists(first_nc)) {
    polygons <- align_polygons_crs(polygons, sf::st_crs(terra::rast(first_nc)))
  }

  meta <- sf::st_drop_geometry(polygons)
  n_poly <- nrow(meta)

  base_dates <- NULL
  value_cols <- vector("list", length(vars))
  names(value_cols) <- unname(BR_DWGD_VAR_TO_COL[vars])

  for (v in vars) {
    res <- extract_br_dwgd_var(
      v,
      year = year,
      polygons = polygons,
      raw_dir = raw_dir,
      max_cells_in_memory = max_cells_in_memory
    )
    if (is.null(base_dates)) {
      base_dates <- res$dates
    } else if (!identical(res$dates, base_dates)) {
      stop(
        sprintf("Date mismatch in BR-DWGD variable '%s' for year %d.", v, year),
        call. = FALSE
      )
    }
    value_cols[[BR_DWGD_VAR_TO_COL[[v]]]] <- res$values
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
    municipal_regions = tibble::tibble(
      MUNICIPALITY = rep(meta$name_muni, each = n_days),
      REGION       = rep(meta$bsca_region, each = n_days),
      UF           = rep(meta$name_state, each = n_days),
      UF_2         = rep(meta$abbrev_state, each = n_days),
      DATE         = rep(base_dates, times = n_poly)
    ),
    municipal = tibble::tibble(
      MUNICIPALITY      = rep(meta$name_muni, each = n_days),
      MUNICIPALITY_CODE = rep(meta$code_muni, each = n_days),
      UF                = rep(meta$name_state, each = n_days),
      UF_2              = rep(meta$abbrev_state, each = n_days),
      DATE              = rep(base_dates, times = n_poly)
    )
  )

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

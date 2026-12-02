# Project Configuration — Special Coffee Climate Change
# Centralizes paths, model metadata, geographic lookups, and column standardization.

load_dotenv_if_exists <- function(path = ".env") {
  if (!file.exists(path)) return(invisible(NULL))
  lines <- readLines(path, warn = FALSE)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  for (line in lines) {
    parts <- strsplit(line, "=", fixed = TRUE)[[1]]
    if (length(parts) >= 2) {
      key <- trimws(parts[1])
      val <- trimws(paste(parts[-1], collapse = "="))
      val <- gsub("^['\"]|['\"]$", "", val)
      if (!nzchar(Sys.getenv(key, unset = ""))) {
        do.call(Sys.setenv, setNames(list(val), key))
      }
    }
  }
  invisible(NULL)
}

load_dotenv_if_exists()

# Directory and file paths -----------------------------------------------------
PATHS <- list(
  # External gridded NetCDF sources (override via .env or environment variables)
  br_dwgd_raw = Sys.getenv("BR_DWGD_RAW_DIR", unset = "../data/BR_DWGD"),
  cmip6_raw   = Sys.getenv("CMIP6_RAW_DIR", unset = "../data/CMIP6"),

  # Project-local data directories
  data_raw          = "data/raw",
  data_processed    = "data/processed",
  geodata           = "data/processed/geodata",
  br_dwgd_processed = "data/processed/BR_DWGD",
  cmip6_processed   = "data/processed/CMIP6",
  climdex           = "data/processed/climdex",
  gof               = "data/processed/gof",
  trends            = "data/processed/trends",

  # Outputs
  plots = "output/plots"
)

# Estimates a safe parallel worker count for memory-intensive raster extraction
# (~0.6-0.8 GB peak per worker when exact_extract loads a full annual grid).
detect_extract_cores <- function(max_cores) {
  env_val <- suppressWarnings(as.integer(Sys.getenv("EXTRACT_NCORES", unset = "")))
  if (!is.na(env_val) && env_val >= 1L) {
    return(min(max_cores, env_val))
  }
  if (file.exists("/proc/meminfo")) {
    mem_lines <- readLines("/proc/meminfo", warn = FALSE)
    total_line <- mem_lines[startsWith(mem_lines, "MemTotal:")]
    if (length(total_line) == 1L) {
      total_kb <- suppressWarnings(as.numeric(gsub("[^0-9]", "", total_line)))
      if (!is.na(total_kb) && total_kb > 0) {
        total_gb <- total_kb / (1024^2)
        mem_cap <- max(1L, as.integer(floor(total_gb / 3)))
        return(min(max_cores, mem_cap))
      }
    }
  }
  min(max_cores, 2L)
}

# Analysis parameters ----------------------------------------------------------
CONFIG <- local({
  ncores <- max(1L, parallel::detectCores(logical = TRUE) - 2L)
  list(
    years_br_dwgd  = 1961:2024,
    years_cmip6    = 1961:2014,
    ncores         = ncores,
    ncores_extract = detect_extract_cores(ncores),
    remapping      = "conservative",
    alpha          = 0.05,

  br_dwgd_vars = c("ETo", "pr", "RH", "Rs", "Tmax", "Tmin", "u2"),

  cmip6_models = c(
    "BCC-ESM1",
    "CMCC-CM2-SR5",
    "CMCC-ESM2",
    "GFDL-ESM4",
    "HadGEM3-GC31-MM",
    "INM-CM4-8",
    "IPSL-CM6A-LR",
    "MIROC6",
    "MM-ENSEMBLE",
    "MPI-ESM1-2-HR",
    "MRI-ESM2-0"
  ),

  # Calendar metadata from `cdo sinfon` for each CMIP6 model
  cmip6_calendars = c(
    "BCC-ESM1"        = "365_day",
    "CMCC-CM2-SR5"    = "365_day",
    "CMCC-ESM2"       = "365_day",
    "GFDL-ESM4"       = "365_day",
    "HadGEM3-GC31-MM" = "360_day",
    "INM-CM4-8"       = "365_day",
    "IPSL-CM6A-LR"    = "gregorian",
    "MIROC6"          = "gregorian",
    "MM-ENSEMBLE"     = "gregorian",
    "MPI-ESM1-2-HR"   = "proleptic_gregorian",
    "MRI-ESM2-0"      = "proleptic_gregorian"
  ),

  # Models that only provide precipitation (no tasmin/tasmax)
  cmip6_prec_only_models = c("CMCC-CM2-SR5"),

  # Selected Climdex indices for visualization
  temp_climdex_indices = c("TXX", "TNN", "DTR", "TN10P", "TN90P", "TX10P", "TX90P", "WSDI"),
  prec_climdex_indices = c("PRCPTOT", "RX1DAY", "RX5DAY", "R95P", "SDII", "R20MM", "CWD", "CDD")
  )
})

# Brazilian states -> macroregions lookup (replaces missing external CSV) ------
BR_MACROREGIONS <- tibble::tribble(
  ~UF_2, ~MACROREGION,
  "AC",  "North",
  "AL",  "Northeast",
  "AM",  "North",
  "AP",  "North",
  "BA",  "Northeast",
  "CE",  "Northeast",
  "DF",  "Central-West",
  "ES",  "Southeast",
  "GO",  "Central-West",
  "MA",  "Northeast",
  "MG",  "Southeast",
  "MS",  "Central-West",
  "MT",  "Central-West",
  "PA",  "North",
  "PB",  "Northeast",
  "PE",  "Northeast",
  "PI",  "Northeast",
  "PR",  "South",
  "RJ",  "Southeast",
  "RN",  "Northeast",
  "RO",  "North",
  "RR",  "North",
  "RS",  "South",
  "SC",  "South",
  "SE",  "Northeast",
  "SP",  "Southeast",
  "TO",  "North"
)

# Helper utilities -------------------------------------------------------------
ensure_dir <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  invisible(path)
}

# Propagates errors captured by parallel::mclapply() instead of returning try-error objects.
check_mc_results <- function(results) {
  errs <- vapply(results, inherits, logical(1), "try-error")
  if (any(errs)) {
    stop(
      "Parallel worker failed: ",
      conditionMessage(attr(results[[which(errs)[1]]], "condition")),
      call. = FALSE
    )
  }
  results
}

# Parallel lapply with real-time progress bar (cli) and fail-fast error handling.
mclapply_progress <- function(X, FUN, ..., mc.cores = CONFIG$ncores, label = "Processing") {
  n <- length(X)
  if (n == 0L) return(list())
  mc.cores <- max(1L, min(as.integer(mc.cores), n))

  results <- vector("list", n)
  use_cli <- cli::is_dynamic_tty()

  if (use_cli) {
    pb <- cli::cli_progress_bar(
      name = label,
      total = n,
      format = "{cli::pb_spin} {cli::pb_name} {cli::pb_bar} {cli::pb_current}/{cli::pb_total} ({cli::pb_percent}) | {cli::pb_elapsed} | ETA: {cli::pb_eta}",
      format_done = "{cli::col_green(cli::symbol$tick)} {cli::pb_name} ({cli::pb_total}/{cli::pb_total}) concluido em {cli::pb_elapsed}.",
      clear = FALSE
    )
    on.exit(cli::cli_progress_done(id = pb), add = TRUE)
    cli::cli_progress_update(id = pb, set = 0L, force = TRUE)
  } else {
    message(sprintf("[0/%d] %s...", n, label))
  }

  if (mc.cores == 1L || .Platform$OS.type == "windows") {
    for (i in seq_len(n)) {
      results[i] <- list(FUN(X[[i]], ...))
      if (use_cli) {
        cli::cli_progress_update(id = pb, set = i, force = TRUE)
      } else {
        message(sprintf("[%d/%d] %s (%.0f%%)", i, n, label, 100 * i / n))
      }
    }
    return(results)
  }

  jobs <- list()
  pid_to_idx <- integer()
  next_idx <- 1L
  done <- 0L

  on.exit({
    if (length(jobs) > 0L) {
      suppressWarnings(tools::pskill(as.integer(names(jobs)), tools::SIGTERM))
      suppressWarnings(try(parallel::mccollect(jobs, wait = TRUE), silent = TRUE))
    }
  }, add = TRUE)

  while (done < n) {
    while (length(jobs) < mc.cores && next_idx <= n) {
      idx <- next_idx
      job <- parallel::mcparallel(
        list(.mc_ok = TRUE, value = FUN(X[[idx]], ...)),
        silent = TRUE
      )
      pid_str <- as.character(job$pid)
      jobs[[pid_str]] <- job
      pid_to_idx[[pid_str]] <- idx
      next_idx <- next_idx + 1L
    }

    finished <- parallel::mccollect(jobs, wait = FALSE, timeout = 0.25)
    if (!is.null(finished) && length(finished) > 0L) {
      for (pid_str in names(finished)) {
        idx <- pid_to_idx[[pid_str]]
        val <- finished[[pid_str]]
        jobs[[pid_str]] <- NULL
        if (inherits(val, "try-error")) {
          err_msg <- conditionMessage(attr(val, "condition"))
          stop("Parallel worker failed (item ", idx, "): ", err_msg, call. = FALSE)
        }
        if (!is.list(val) || !isTRUE(val$.mc_ok)) {
          stop(
            "Parallel worker terminated unexpectedly (item ", idx,
            ") — possible out-of-memory (OOM) kill. Try reducing mc.cores.",
            call. = FALSE
          )
        }
        results[idx] <- list(val$value)
        done <- done + 1L
      }
      if (use_cli) {
        cli::cli_progress_update(id = pb, set = done, force = TRUE)
      } else {
        message(sprintf("[%d/%d] %s (%.0f%%)", done, n, label, 100 * done / n))
      }
    } else if (use_cli) {
      cli::cli_progress_update(id = pb, set = done)
    }
  }

  results
}

# Harmonizes legacy Parquet column names (BSCA_REGION -> REGION, PR -> PREC, etc.)
# so analysis scripts work seamlessly with both existing and newly extracted files.
standardize_climate_columns <- function(df) {
  rename_map <- c(
    REGION = "BSCA_REGION",
    PREC   = "PR",
    ETO    = "ETo",
    RS     = "Rs"
  )
  present <- rename_map[rename_map %in% names(df) & !(names(rename_map) %in% names(df))]
  if (length(present) > 0) {
    df <- dplyr::rename(df, dplyr::all_of(present))
  }
  df
}

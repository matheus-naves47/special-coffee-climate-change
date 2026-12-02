# ETCCDI Climdex Climate Extremes Indices Helpers
# Pure functions without implicit global state.

compute_climdex_series <- function(df, calendar = "gregorian", prec_only = FALSE) {
  df <- df |>
    dplyr::arrange(DATE) |>
    dplyr::mutate(DATE_CHR = as.character(DATE))

  dates_pcict <- PCICt::as.PCICt(df$DATE_CHR, cal = calendar)
  years_vec <- sort(unique(lubridate::year(df$DATE)))
  n_years <- length(years_vec)

  if (prec_only) {
    input <- climdex.pcic::climdexInput.raw(
      prec = df$PREC,
      prec.dates = dates_pcict,
      northern.hemisphere = FALSE
    )

    na_vec <- rep(NA_real_, n_years)
    return(tibble::tibble(
      YEAR    = years_vec,
      CDD     = climdex.pcic::climdex.cdd(input),
      CSDI    = na_vec,
      CWD     = climdex.pcic::climdex.cwd(input),
      DTR     = na_vec,
      FD      = na_vec,
      GSL     = na_vec,
      ID      = na_vec,
      PRCPTOT = climdex.pcic::climdex.prcptot(input),
      R10MM   = climdex.pcic::climdex.r10mm(input),
      R20MM   = climdex.pcic::climdex.r20mm(input),
      R95P    = climdex.pcic::climdex.r95ptot(input),
      R99P    = climdex.pcic::climdex.r99ptot(input),
      RX1DAY  = climdex.pcic::climdex.rx1day(input, freq = "annual"),
      RX5DAY  = climdex.pcic::climdex.rx5day(input, freq = "annual"),
      SDII    = climdex.pcic::climdex.sdii(input),
      SU      = na_vec,
      TN10P   = na_vec,
      TN90P   = na_vec,
      TNN     = na_vec,
      TNX     = na_vec,
      TR      = na_vec,
      TX10P   = na_vec,
      TX90P   = na_vec,
      TXN     = na_vec,
      TXX     = na_vec,
      WSDI    = na_vec
    ))
  }

  input <- climdex.pcic::climdexInput.raw(
    tmax = df$TMAX,
    tmin = df$TMIN,
    prec = df$PREC,
    tmax.dates = dates_pcict,
    tmin.dates = dates_pcict,
    prec.dates = dates_pcict,
    northern.hemisphere = FALSE
  )

  tibble::tibble(
    YEAR    = years_vec,
    CDD     = climdex.pcic::climdex.cdd(input),
    CSDI    = climdex.pcic::climdex.csdi(input),
    CWD     = climdex.pcic::climdex.cwd(input),
    DTR     = climdex.pcic::climdex.dtr(input, freq = "annual"),
    FD      = climdex.pcic::climdex.fd(input),
    GSL     = climdex.pcic::climdex.gsl(input),
    ID      = climdex.pcic::climdex.id(input),
    PRCPTOT = climdex.pcic::climdex.prcptot(input),
    R10MM   = climdex.pcic::climdex.r10mm(input),
    R20MM   = climdex.pcic::climdex.r20mm(input),
    R95P    = climdex.pcic::climdex.r95ptot(input),
    R99P    = climdex.pcic::climdex.r99ptot(input),
    RX1DAY  = climdex.pcic::climdex.rx1day(input, freq = "annual"),
    RX5DAY  = climdex.pcic::climdex.rx5day(input, freq = "annual"),
    SDII    = climdex.pcic::climdex.sdii(input),
    SU      = climdex.pcic::climdex.su(input),
    TN10P   = climdex.pcic::climdex.tn10p(input, freq = "annual"),
    TN90P   = climdex.pcic::climdex.tn90p(input, freq = "annual"),
    TNN     = climdex.pcic::climdex.tnn(input, freq = "annual"),
    TNX     = climdex.pcic::climdex.tnx(input, freq = "annual"),
    TR      = climdex.pcic::climdex.tr(input),
    TX10P   = climdex.pcic::climdex.tx10p(input, freq = "annual"),
    TX90P   = climdex.pcic::climdex.tx90p(input, freq = "annual"),
    TXN     = climdex.pcic::climdex.txn(input, freq = "annual"),
    TXX     = climdex.pcic::climdex.txx(input, freq = "annual"),
    WSDI    = climdex.pcic::climdex.wsdi(input)
  )
}

compute_climdex_by_region <- function(df_model,
                                      model_name,
                                      calendar = "gregorian",
                                      prec_only = FALSE,
                                      ncores = 1L) {
  df_model <- standardize_climate_columns(df_model)
  regions <- unique(df_model$REGION)

  results <- parallel::mclapply(regions, function(reg) {
    df_reg <- dplyr::filter(df_model, REGION == reg)
    idx_df <- compute_climdex_series(df_reg, calendar = calendar, prec_only = prec_only)
    dplyr::mutate(idx_df, MODEL = model_name, REGION = reg, .before = YEAR)
  }, mc.cores = ncores)

  dplyr::bind_rows(results)
}

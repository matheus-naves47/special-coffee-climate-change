# Climate Trend & Change-Point Analysis Helpers (Mann-Kendall + Pettitt)

run_mk_pettitt <- function(series, years, alpha = 0.05) {
  mk <- trend::mk.test(series)
  ptt <- trend::pettitt.test(series)
  cp_idx <- as.integer(ptt$estimate[[1]])
  n <- length(series)

  mu1 <- mean(series[seq_len(cp_idx)], na.rm = TRUE)
  mu2 <- if (cp_idx < n) {
    mean(series[(cp_idx + 1L):n], na.rm = TRUE)
  } else {
    NA_real_
  }

  mk_s <- as.numeric(mk$estimates[[1]])
  mk_p <- as.numeric(mk$p.value)
  mk_trend <- dplyr::case_when(
    mk_s > 0 && mk_p < alpha ~ "increasing",
    mk_s < 0 && mk_p < alpha ~ "decreasing",
    TRUE ~ "no trend"
  )

  tibble::tibble(
    MK_trend = mk_trend,
    MK_p     = mk_p,
    MK_z     = as.numeric(mk$statistic),
    MK_S     = mk_s,
    MK_varS  = as.numeric(mk$estimates[[2]]),
    MK_tau   = as.numeric(mk$estimates[[3]]),
    PTT_cp   = years[cp_idx],
    PTT_p    = as.numeric(ptt$p.value),
    PTT_U    = as.numeric(ptt$statistic),
    PTT_mu1  = mu1,
    PTT_mu2  = mu2
  )
}

compute_trends_by_group <- function(df_annual,
                                    group_cols,
                                    vars = c("TMIN", "TMAX", "PREC"),
                                    year_col = "YEAR",
                                    alpha = 0.05) {
  df_annual <- standardize_climate_columns(df_annual)
  groups <- df_annual |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
    dplyr::group_split()

  results <- lapply(groups, function(df_grp) {
    df_grp <- dplyr::arrange(df_grp, .data[[year_col]])
    meta <- df_grp[1, group_cols, drop = FALSE]
    years <- df_grp[[year_col]]

    lapply(vars, function(v) {
      stats_df <- run_mk_pettitt(df_grp[[v]], years = years, alpha = alpha)
      dplyr::bind_cols(meta, tibble::tibble(VARIABLE = v), stats_df)
    }) |> dplyr::bind_rows()
  })

  dplyr::bind_rows(results)
}

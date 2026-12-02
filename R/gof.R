# Goodness-of-Fit (GoF) & Climdex KGE Evaluation Helpers
# Evaluates CMIP6 historical simulations against BR-DWGD observations.

compute_gof_single_var <- function(sim, obs, meta) {
  hydroGOF::gof(sim = sim, obs = obs, na.rm = TRUE) |>
    tibble::as_tibble(rownames = "GOF") |>
    tidyr::pivot_wider(names_from = GOF, values_from = V1) |>
    dplyr::bind_cols(tibble::as_tibble(meta)) |>
    dplyr::relocate(dplyr::all_of(names(meta)), .before = 1)
}

align_sim_obs <- function(df_sim, df_obs, vars) {
  df_sim <- standardize_climate_columns(df_sim)
  df_obs <- standardize_climate_columns(df_obs)

  df_obs |>
    dplyr::select(REGION, UF, UF_2, DATE, dplyr::all_of(vars)) |>
    dplyr::inner_join(
      df_sim |> dplyr::select(REGION, UF, UF_2, DATE, dplyr::all_of(vars)),
      by = c("REGION", "UF", "UF_2", "DATE"),
      suffix = c("_obs", "_sim")
    )
}

compute_gof_by_region <- function(df_sim,
                                  df_obs,
                                  model,
                                  remapping = "conservative",
                                  prec_only_models = CONFIG$cmip6_prec_only_models) {
  vars <- if (model %in% prec_only_models) c("PREC") else c("TMIN", "TMAX", "PREC")
  aligned <- align_sim_obs(df_sim, df_obs, vars)
  regions <- unique(aligned$REGION)

  rows <- lapply(regions, function(reg) {
    sub <- dplyr::filter(aligned, REGION == reg)
    uf2 <- sub$UF_2[1]
    lapply(vars, function(v) {
      compute_gof_single_var(
        sim  = sub[[paste0(v, "_sim")]],
        obs  = sub[[paste0(v, "_obs")]],
        meta = list(
          REGION    = reg,
          UF_2      = uf2,
          MODEL     = model,
          VARIABLE  = v,
          REMAPPING = remapping
        )
      )
    }) |> dplyr::bind_rows()
  })

  dplyr::bind_rows(rows)
}

compute_gof_by_model <- function(df_sim,
                                 df_obs,
                                 model,
                                 remapping = "conservative",
                                 prec_only_models = CONFIG$cmip6_prec_only_models) {
  vars <- if (model %in% prec_only_models) c("PREC") else c("TMIN", "TMAX", "PREC")
  aligned <- align_sim_obs(df_sim, df_obs, vars)

  lapply(vars, function(v) {
    compute_gof_single_var(
      sim  = aligned[[paste0(v, "_sim")]],
      obs  = aligned[[paste0(v, "_obs")]],
      meta = list(
        MODEL     = model,
        VARIABLE  = v,
        REMAPPING = remapping
      )
    )
  }) |> dplyr::bind_rows()
}

compute_climdex_kge <- function(df_climdex_sim,
                                df_climdex_obs,
                                indices,
                                remapping = "Conservative") {
  models <- unique(df_climdex_sim$MODEL)
  regions <- unique(df_climdex_obs$REGION)

  rows <- lapply(models, function(mod) {
    df_mod <- dplyr::filter(df_climdex_sim, MODEL == mod)
    if ("REMAPPING" %in% names(df_mod)) {
      df_mod <- dplyr::filter(df_mod, REMAPPING == remapping)
    }

    lapply(regions, function(reg) {
      sub_sim <- dplyr::filter(df_mod, REGION == reg) |> dplyr::arrange(YEAR)
      sub_obs <- dplyr::filter(df_climdex_obs, REGION == reg) |> dplyr::arrange(YEAR)
      joined <- dplyr::inner_join(sub_obs, sub_sim, by = c("REGION", "YEAR"), suffix = c("_obs", "_sim"))

      lapply(indices, function(idx) {
        sim_vals <- joined[[paste0(idx, "_sim")]]
        obs_vals <- joined[[paste0(idx, "_obs")]]
        kge_val <- if (all(is.na(sim_vals)) || all(is.na(obs_vals))) {
          NA_real_
        } else {
          hydroGOF::KGE(sim = sim_vals, obs = obs_vals, na.rm = TRUE)
        }

        tibble::tibble(
          REGION    = reg,
          MODEL     = mod,
          INDEX     = idx,
          REMAPPING = remapping,
          KGE       = as.numeric(kge_val)
        )
      }) |> dplyr::bind_rows()
    }) |> dplyr::bind_rows()
  })

  dplyr::bind_rows(rows)
}

select_lowest_bias_models <- function(df_gof) {
  df_gof |>
    dplyr::group_by(REGION, VARIABLE, REMAPPING) |>
    dplyr::slice_min(order_by = abs(ME), n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
}

build_gof_latex_table <- function(df_gof, macroregions, model, variable, columns) {
  df_gof |>
    dplyr::filter(MODEL == model, VARIABLE == variable) |>
    dplyr::left_join(macroregions, by = "UF_2") |>
    dplyr::relocate(MACROREGION, .before = REGION) |>
    dplyr::arrange(MACROREGION, UF_2, REGION) |>
    dplyr::select(dplyr::all_of(columns)) |>
    kableExtra::kbl("latex", booktabs = TRUE)
}

# Visualization Helpers (Taylor Diagrams & Portrait Heatmaps)

theme_portrait <- function() {
  ggplot2::theme_bw() +
    ggplot2::theme(
      axis.title.x      = ggplot2::element_blank(),
      axis.title.y      = ggplot2::element_blank(),
      legend.title      = ggplot2::element_blank(),
      legend.box.margin = ggplot2::margin(5, 5, 0, 0),
      axis.text.x       = ggplot2::element_text(hjust = 1, angle = 90, face = "bold"),
      axis.text.y       = ggplot2::element_text(face = "bold"),
      plot.title        = ggplot2::element_text(hjust = 0.5),
      plot.subtitle     = ggplot2::element_text(hjust = 0.5),
      panel.border      = ggplot2::element_blank()
    )
}

plot_taylor_diagram <- function(data,
                                var_prefix,
                                models,
                                palette,
                                output_file = NULL,
                                width = 8,
                                height = 7) {
  ref_col <- paste0(var_prefix, "_DWGD")
  if (!(ref_col %in% names(data))) {
    stop("Reference column not found in data: ", ref_col, call. = FALSE)
  }

  model_cols <- stringr::str_replace_all(paste0(var_prefix, "_", models), "-", "_")
  available_idx <- which(model_cols %in% names(data))
  if (length(available_idx) == 0) {
    stop("No model columns found for variable prefix: ", var_prefix, call. = FALSE)
  }

  if (!is.null(output_file)) {
    grDevices::postscript(
      file = output_file,
      width = width,
      height = height,
      horizontal = FALSE,
      onefile = FALSE,
      paper = "special"
    )
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  first_idx <- available_idx[1]
  pch_vec <- c(19, seq_len(length(models))[-1])

  plotrix::taylor.diagram(
    ref       = data[[ref_col]],
    model     = data[[model_cols[first_idx]]],
    normalize = TRUE,
    col       = palette[first_idx],
    pch       = pch_vec[first_idx],
    main      = var_prefix,
    pcex      = 1.5
  )

  for (i in available_idx[-1]) {
    plotrix::taylor.diagram(
      ref       = data[[ref_col]],
      model     = data[[model_cols[i]]],
      normalize = TRUE,
      col       = palette[i],
      pch       = pch_vec[i],
      pcex      = 1.5,
      add       = TRUE
    )
  }

  graphics::legend(
    "topright",
    legend = models[available_idx],
    pch    = pch_vec[available_idx],
    col    = palette[available_idx],
    ncol   = 1,
    cex    = 0.8,
    pt.cex = 1.3
  )

  invisible(output_file)
}

plot_gof_portrait <- function(df_gof, metric, title, palette_name, n_colors = 11) {
  ggplot2::ggplot(df_gof, ggplot2::aes(x = MODEL, y = REGION, fill = .data[[metric]])) +
    ggplot2::geom_tile(colour = "black") +
    ggplot2::scale_fill_gradientn(colours = RColorBrewer::brewer.pal(n_colors, palette_name)) +
    ggplot2::labs(title = title) +
    ggplot2::guides(fill = ggplot2::guide_colorbar(barheight = 15)) +
    theme_portrait() +
    ggplot2::facet_grid(~ VARIABLE)
}

plot_climdex_kge_portrait <- function(df_kge, indices, title, subtitle) {
  df_kge |>
    dplyr::filter(INDEX %in% indices) |>
    ggplot2::ggplot(ggplot2::aes(x = MODEL, y = REGION, fill = KGE)) +
    ggplot2::geom_tile(colour = "black") +
    ggplot2::scale_fill_gradientn(colours = RColorBrewer::brewer.pal(11, "RdGy")) +
    ggplot2::labs(title = title, subtitle = subtitle) +
    ggplot2::guides(fill = ggplot2::guide_colorbar(barheight = 15)) +
    theme_portrait() +
    ggplot2::facet_grid(~ INDEX)
}

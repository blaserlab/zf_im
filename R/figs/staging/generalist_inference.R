

inf_dataset_map <- c(
  keyence = "Keyence",
  chem_screen = "Chem Screen\n(Cropped to CHT)"
)

inf_dataset_order <- names(inf_dataset_map)

scale_palette_name <- "Dark2"
metric_x_limits <- c(0, 0.8)

interhuman_vals <- full_img_ns_met_df |>
  dplyr::filter(method == "interhuman") |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(
    interhuman_f1 = mean(f1, na.rm = TRUE),
    .groups = "drop"
  )

get_rel_scale_colors <- function(x, palette_name = "Dark2") {
  levs <- sort(unique(as.character(x)), na.last = TRUE)
  levs <- levs[!is.na(levs)]

  n <- length(levs)

  if (n == 0) {
    return(character(0))
  }

  base_cols <- RColorBrewer::brewer.pal(
    n = max(3, min(8, n)),
    name = palette_name
  )

  cols <- if (n <= length(base_cols)) {
    base_cols[seq_len(n)]
  } else {
    grDevices::colorRampPalette(base_cols)(n)
  }

  stats::setNames(cols, levs)
}

summarise_and_get_best_run_df <- function(
    df,
    run_cols,
    threshold_value = 0.5,
    threshold_tol = 1e-3,
    metric_to_rank = "mean_f1"
) {
  stopifnot(is.character(run_cols))

  missing_cols <- setdiff(c("file", "threshold", "tp", "fp", "fn", run_cols), names(df))

  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  df_thresh <- df |>
    dplyr::filter(abs(threshold - threshold_value) < threshold_tol)

  summary_df <- df_thresh |>
    dplyr::group_by(file, dplyr::across(dplyr::all_of(run_cols))) |>
    dplyr::summarise(
      tp = sum(tp, na.rm = TRUE),
      fp = sum(fp, na.rm = TRUE),
      fn = sum(fn, na.rm = TRUE),

      tp_in_cht = if ("tp_in_cht" %in% names(df_thresh)) sum(tp_in_cht, na.rm = TRUE) else NA_real_,
      fp_in_cht = if ("fp_in_cht" %in% names(df_thresh)) sum(fp_in_cht, na.rm = TRUE) else NA_real_,
      fn_in_cht = if ("fn_in_cht" %in% names(df_thresh)) sum(fn_in_cht, na.rm = TRUE) else NA_real_,

      tp_out_cht = if ("tp_out_cht" %in% names(df_thresh)) sum(tp_out_cht, na.rm = TRUE) else NA_real_,
      fp_out_cht = if ("fp_out_cht" %in% names(df_thresh)) sum(fp_out_cht, na.rm = TRUE) else NA_real_,
      fn_out_cht = if ("fn_out_cht" %in% names(df_thresh)) sum(fn_out_cht, na.rm = TRUE) else NA_real_,

      ap = if ("ap" %in% names(df_thresh)) mean(ap, na.rm = TRUE) else NA_real_,
      ap_in_cht = if ("ap_in_cht" %in% names(df_thresh)) mean(ap_in_cht, na.rm = TRUE) else NA_real_,
      ap_out_cht = if ("ap_out_cht" %in% names(df_thresh)) mean(ap_out_cht, na.rm = TRUE) else NA_real_,

      .groups = "drop"
    ) |>
    dplyr::mutate(
      precision = dplyr::if_else(tp + fp == 0, 0, tp / (tp + fp)),
      recall = dplyr::if_else(tp + fn == 0, 0, tp / (tp + fn)),
      f1 = dplyr::if_else(
        precision + recall == 0,
        0,
        2 * precision * recall / (precision + recall)
      ),

      precision_in_cht = dplyr::if_else(
        is.na(tp_in_cht + fp_in_cht) | tp_in_cht + fp_in_cht == 0,
        0,
        tp_in_cht / (tp_in_cht + fp_in_cht)
      ),
      recall_in_cht = dplyr::if_else(
        is.na(tp_in_cht + fn_in_cht) | tp_in_cht + fn_in_cht == 0,
        0,
        tp_in_cht / (tp_in_cht + fn_in_cht)
      ),
      f1_in_cht = dplyr::if_else(
        precision_in_cht + recall_in_cht == 0,
        0,
        2 * precision_in_cht * recall_in_cht / (precision_in_cht + recall_in_cht)
      ),

      precision_out_cht = dplyr::if_else(
        is.na(tp_out_cht + fp_out_cht) | tp_out_cht + fp_out_cht == 0,
        0,
        tp_out_cht / (tp_out_cht + fp_out_cht)
      ),
      recall_out_cht = dplyr::if_else(
        is.na(tp_out_cht + fn_out_cht) | tp_out_cht + fn_out_cht == 0,
        0,
        tp_out_cht / (tp_out_cht + fn_out_cht)
      ),
      f1_out_cht = dplyr::if_else(
        precision_out_cht + recall_out_cht == 0,
        0,
        2 * precision_out_cht * recall_out_cht / (precision_out_cht + recall_out_cht)
      )
    ) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(run_cols))) |>
    dplyr::summarise(
      mean_tp = mean(tp, na.rm = TRUE),
      mean_fp = mean(fp, na.rm = TRUE),
      mean_fn = mean(fn, na.rm = TRUE),

      mean_tp_in_cht = mean(tp_in_cht, na.rm = TRUE),
      mean_fp_in_cht = mean(fp_in_cht, na.rm = TRUE),
      mean_fn_in_cht = mean(fn_in_cht, na.rm = TRUE),

      mean_tp_out_cht = mean(tp_out_cht, na.rm = TRUE),
      mean_fp_out_cht = mean(fp_out_cht, na.rm = TRUE),
      mean_fn_out_cht = mean(fn_out_cht, na.rm = TRUE),

      mean_precision = mean(precision, na.rm = TRUE),
      mean_recall = mean(recall, na.rm = TRUE),
      mean_f1 = mean(f1, na.rm = TRUE),
      mean_ap = mean(ap, na.rm = TRUE),

      mean_precision_in_cht = mean(precision_in_cht, na.rm = TRUE),
      mean_recall_in_cht = mean(recall_in_cht, na.rm = TRUE),
      mean_f1_in_cht = mean(f1_in_cht, na.rm = TRUE),
      mean_ap_in_cht = mean(ap_in_cht, na.rm = TRUE),

      mean_precision_out_cht = mean(precision_out_cht, na.rm = TRUE),
      mean_recall_out_cht = mean(recall_out_cht, na.rm = TRUE),
      mean_f1_out_cht = mean(f1_out_cht, na.rm = TRUE),
      mean_ap_out_cht = mean(ap_out_cht, na.rm = TRUE),

      n_files = dplyr::n(),
      .groups = "drop"
    )

  if (!metric_to_rank %in% names(summary_df)) {
    stop("metric_to_rank not found in summary_df: ", metric_to_rank)
  }

  best_run <- summary_df |>
    dplyr::group_by(dataset) |>
    dplyr::slice_max(
      order_by = .data[[metric_to_rank]],
      n = 1,
      with_ties = FALSE
    ) |>
    dplyr::ungroup()

  best_run_df <- df_thresh |>
    dplyr::semi_join(
      best_run |> dplyr::select(dplyr::all_of(run_cols)),
      by = run_cols
    )

  list(
    summary_df = summary_df,
    best_run = best_run,
    best_run_df = best_run_df
  )
}

cellpose_sam_res <- summarise_and_get_best_run_df(
  cellpose_inf,
  run_cols = c(
    "diameter",
    "rel_scale",
    "flow_threshold",
    "cellprob_threshold",
    "niter",
    "dataset"
  )
)

cellpose_sam_summary <- cellpose_sam_res$summary_df

stardist_res <- summarise_and_get_best_run_df(
  stardist_inf,
  run_cols = c(
    "pretrained_model",
    "normalize_low",
    "normalize_high",
    "rel_scale",
    "stardist_base_scale",
    "effective_scale",
    "nms_thresh",
    "prob_thresh",
    "stardist_avg_diameter",
    "estimated_dataset_diameter",
    "crop_to_cht_bbox",
    "cht_bbox_halo",
    "dataset"
  )
)

stardist_summary <- stardist_res$summary_df

ms_sam_res <- summarise_and_get_best_run_df(
  microsam_inf,
  run_cols = c(
    "rel_scale",
    "tile_shape",
    "halo",
    "mode",
    "center_distance_threshold",
    "boundary_distance_threshold",
    "foreground_threshold",
    "distance_smoothing",
    "foreground_smoothing",
    "dataset"
  )
)

ms_summary <- ms_sam_res$summary_df

plot_generalist_inf_allpoints_star_best <- function(
    stardist_summary,
    cellpose_summary,
    microsam_summary,
    dataset_map,
    dataset_order = names(dataset_map),
    y_limits = c(0, 0.85),
    palette_name = "Dark2",
    interhuman_df = NULL,
    jitter_width = 0.14,
    interhuman_label_offset = 0.025,
    show_best_star = TRUE
) {

  scale_levels <- c(
    "Native",
    "0.25×",
    "0.50×",
    "0.75×",
    "1.0×",
    "1.5×"
  )

  rescaled_levels <- setdiff(scale_levels, "Native")

  rescaled_cols <- RColorBrewer::brewer.pal(
    n = max(3, length(rescaled_levels)),
    name = palette_name
  )[seq_along(rescaled_levels)]

  fill_vals <- c(
    "Native" = "#BDBDBD",
    stats::setNames(rescaled_cols, rescaled_levels)
  )

  names(fill_vals) <- scale_levels

  method_levels <- c(
    "Cellpose-SAM",
    "Micro-SAM",
    "StarDist-fluo",
    "StarDist-dsb2018"
  )

  combined_summary <- dplyr::bind_rows(
    stardist_summary |>
      dplyr::mutate(
        method_family = dplyr::case_when(
          pretrained_model == "2D_versatile_fluo" ~ "StarDist-fluo",
          pretrained_model == "2D_paper_dsb2018" ~ "StarDist-dsb2018",
          TRUE ~ as.character(pretrained_model)
        )
      ),

    cellpose_summary |>
      dplyr::mutate(
        method_family = "Cellpose-SAM"
      ),

    microsam_summary |>
      dplyr::mutate(
        method_family = "Micro-SAM"
      )
  ) |>
    dplyr::filter(dataset %in% dataset_order) |>
    dplyr::mutate(
      dataset = factor(dataset, levels = dataset_order),
      method_family = factor(method_family, levels = method_levels),

      rel_scale_label = dplyr::case_when(
        is.na(rel_scale) ~ "Native",
        as.character(rel_scale) %in% c("0.25") ~ "0.25×",
        as.character(rel_scale) %in% c("0.5", "0.50") ~ "0.50×",
        as.character(rel_scale) %in% c("0.75") ~ "0.75×",
        as.character(rel_scale) %in% c("1", "1.0") ~ "1.0×",
        as.character(rel_scale) %in% c("1.5", "1.50") ~ "1.5×",
        TRUE ~ as.character(rel_scale)
      ),

      rel_scale_label = factor(
        rel_scale_label,
        levels = scale_levels
      )
    )

  best_pts <- combined_summary |>
    dplyr::filter(method_family != "StarDist-dsb2018") |>
    dplyr::group_by(dataset, method_family) |>
    dplyr::slice_max(
      order_by = mean_f1,
      n = 1,
      with_ties = FALSE
    ) |>
    dplyr::ungroup()

  p <- ggplot2::ggplot(
    combined_summary,
    ggplot2::aes(
      x = method_family,
      y = mean_f1,
      fill = rel_scale_label
    )
  ) +
    ggplot2::geom_point(
      shape = 21,
      colour = "grey20",
      stroke = 0.25,
      alpha = 0.50,
      size = 1.5,
      position = ggplot2::position_jitter(
        width = jitter_width,
        height = 0,
        seed = 1
      ),
      show.legend = TRUE
    )

  if (!is.null(interhuman_df)) {
    interhuman_plot_df <- interhuman_df |>
      dplyr::filter(dataset %in% dataset_order) |>
      dplyr::mutate(
        dataset = factor(dataset, levels = dataset_order),
        method_family = factor("StarDist-dsb2018", levels = method_levels),
        interhuman_label_y = interhuman_f1 - interhuman_label_offset,
        interhuman_label = "Inter-human agreement"
      )

    p <- p +
      ggplot2::geom_hline(
        data = interhuman_plot_df,
        ggplot2::aes(yintercept = interhuman_f1),
        inherit.aes = FALSE,
        linetype = "dashed",
        linewidth = 0.35,
        colour = "grey35"
      ) +
      ggplot2::geom_text(
        data = interhuman_plot_df,
        ggplot2::aes(
          x = method_family,
          y = interhuman_label_y,
          label = interhuman_label
        ),
        inherit.aes = FALSE,
        hjust = 1.0,
        vjust = 1.0,
        size = 2.1,
        colour = "grey35"
      )
  }

  p <- p +
    ggplot2::facet_wrap(
      ~dataset,
      nrow = 1,
      labeller = ggplot2::as_labeller(dataset_map)
    ) +
    ggplot2::scale_y_continuous(
      breaks = c(0.25, 0.50, 0.75),
      labels = c("0.25", "0.50", "0.75"),
      expand = ggplot2::expansion(mult = c(0.02, 0.04))
    ) +
    ggplot2::coord_cartesian(
      ylim = y_limits
    ) +
    ggplot2::scale_fill_manual(
      values = fill_vals,
      name = "Rescaling\nto goal diam.",
      drop = FALSE
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Mean F1 Per Param Combo"
    ) +
    ggplot2::theme(
      legend.position = "right",
      legend.direction = "vertical",
      legend.box = "vertical"
    ) +
    theme_x30 +
    cowplot::panel_border(color = "grey60", size = 0.6)

  if (show_best_star) {
    p <- p +
      ggplot2::geom_point(
        data = best_pts,
        ggplot2::aes(
          x = method_family,
          y = mean_f1
        ),
        inherit.aes = FALSE,
        shape = 8,
        size = 5.3,
        colour = "white",
        show.legend = FALSE
      ) +
      ggplot2::geom_point(
        data = best_pts,
        ggplot2::aes(
          x = method_family,
          y = mean_f1,
          shape = "Best params"
        ),
        inherit.aes = FALSE,
        size = 4.0,
        colour = "black",
        show.legend = TRUE
      ) +
      ggplot2::scale_shape_manual(
        values = c("Best params" = 8),
        name = NULL
      ) +
      ggplot2::guides(
        fill = ggplot2::guide_legend(
          order = 1,
          ncol = 1,
          byrow = TRUE,
          override.aes = list(
            shape = 21,
            colour = "grey20",
            size = 2.8,
            alpha = 1
          )
        ),
        shape = ggplot2::guide_legend(
          order = 2,
          override.aes = list(
            shape = 8,
            size = 4.0,
            colour = "black",
            alpha = 1
          )
        )
      )
  } else {
    p <- p +
      ggplot2::guides(
        fill = ggplot2::guide_legend(
          order = 1,
          ncol = 1,
          byrow = TRUE,
          override.aes = list(
            shape = 21,
            colour = "grey20",
            size = 2.8,
            alpha = 1
          )
        )
      )
  }

  p
}

generalist_inf_allpoints <- plot_generalist_inf_allpoints_star_best(
  stardist_summary = stardist_summary,
  cellpose_summary = cellpose_sam_summary,
  microsam_summary = ms_summary,
  dataset_map = inf_dataset_map,
  dataset_order = inf_dataset_order,
  y_limits = c(0, 0.80),
  palette_name = scale_palette_name,
  interhuman_df = interhuman_vals,
  jitter_width = 0.14,
  show_best_star = FALSE
)
generalist_inf_allpoints

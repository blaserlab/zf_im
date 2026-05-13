inf_dataset_map <- c(
  "keyence"     = "Keyence",
  "chem_screen" = "Chem Screen\n(Cropped to CHT)"
  )
inf_dataset_order <- names(inf_dataset_map)

scale_palette_name <- "Dark2"
metric_y_limits <- c(0,1)

## for interhuman results
interhuman_vals <- full_img_ns_met_df |>
  dplyr::filter(method == "interhuman") |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(interhuman_f1 = mean(f1, na.rm = TRUE), .groups = "drop")

get_rel_scale_colors <- function(x, palette_name = scale_palette_name) {
  levs <- sort(unique(as.character(x)), na.last = TRUE)
  n <- length(levs)
  base_cols <- brewer.pal(max(3, min(8, n)), palette_name)
  cols <- if (n <= length(base_cols)) {
    base_cols[seq_len(n)]
  } else {
    colorRampPalette(base_cols)(n)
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

  df_thresh <- df |>
    filter(abs(threshold - threshold_value) < threshold_tol)

  summary_df <- df_thresh |>
    group_by(file, across(all_of(run_cols))) |>
    summarise(
      tp = sum(tp, na.rm = TRUE),
      fp = sum(fp, na.rm = TRUE),
      fn = sum(fn, na.rm = TRUE),

      tp_in_cht = sum(tp_in_cht, na.rm = TRUE),
      fp_in_cht = sum(fp_in_cht, na.rm = TRUE),
      fn_in_cht = sum(fn_in_cht, na.rm = TRUE),

      tp_out_cht = sum(tp_out_cht, na.rm = TRUE),
      fp_out_cht = sum(fp_out_cht, na.rm = TRUE),
      fn_out_cht = sum(fn_out_cht, na.rm = TRUE),

      ap = mean(ap, na.rm = TRUE),
      ap_in_cht = mean(ap_in_cht, na.rm = TRUE),
      ap_out_cht = mean(ap_out_cht, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      precision = if_else(tp + fp == 0, 0, tp / (tp + fp)),
      recall = if_else(tp + fn == 0, 0, tp / (tp + fn)),
      f1 = if_else(precision + recall == 0, 0, 2 * precision * recall / (precision + recall)),
      precision_in_cht = if_else(tp_in_cht + fp_in_cht == 0, 0, tp_in_cht / (tp_in_cht + fp_in_cht)),
      recall_in_cht = if_else(tp_in_cht + fn_in_cht == 0, 0, tp_in_cht / (tp_in_cht + fn_in_cht)),
      f1_in_cht = if_else(
        precision_in_cht + recall_in_cht == 0,
        0,
        2 * precision_in_cht * recall_in_cht / (precision_in_cht + recall_in_cht)
      ),

      precision_out_cht = if_else(tp_out_cht + fp_out_cht == 0, 0, tp_out_cht / (tp_out_cht + fp_out_cht)),
      recall_out_cht = if_else(tp_out_cht + fn_out_cht == 0, 0, tp_out_cht / (tp_out_cht + fn_out_cht)),
      f1_out_cht = if_else(
        precision_out_cht + recall_out_cht == 0,
        0,
        2 * precision_out_cht * recall_out_cht / (precision_out_cht + recall_out_cht)
      )
    ) |>
    group_by(across(all_of(run_cols))) |>
    summarise(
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

  best_run <- summary_df |>
    group_by(dataset) |>
    slice_max(.data[[metric_to_rank]], n = 1, with_ties = FALSE) |>
    ungroup()

  best_run_df <- df_thresh |>
    semi_join(
      best_run |> select(all_of(run_cols)),
      by = run_cols
    )

  list(
    summary_df = summary_df,
    best_run = best_run,
    best_run_df = best_run_df
  )
}

plot_run_summary_jitter_facet_model <- function(
    stardist_summary,
    cellpose_summary,
    microsam_summary,
    dataset_map,
    y_limits = c(0, 1),
    palette_name = "Dark2",
    interhuman_df = NULL
) {

  combined_summary <- dplyr::bind_rows(
    stardist_summary |>
      dplyr::mutate(
        model = "StarDist",
        shape_group = as.character(pretrained_model)
      ),

    cellpose_summary |>
      dplyr::mutate(
        model = "Cellpose-SAM",
        shape_group = "Cellpose-SAM"
      ),

    microsam_summary |>
      dplyr::mutate(
        model = "microSAM vit_b_lm",
        shape_group = "microSAM vit_b_lm"
      )
  ) |>
    dplyr::mutate(
      model = factor(model, levels = c("StarDist", "Cellpose-SAM", "microSAM")),
      dataset = factor(dataset, levels = names(dataset_map)),
      rel_scale = factor(rel_scale)
    )

  best_pts <- combined_summary |>
    dplyr::group_by(model, dataset) |>
    dplyr::slice_max(mean_f1, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()

  color_vals <- get_rel_scale_colors(
    combined_summary$rel_scale,
    palette_name = palette_name
  )

  p_combined <- ggplot2::ggplot(
    combined_summary,
    ggplot2::aes(
      x = model,
      y = mean_f1,
      color = rel_scale,
      shape = shape_group
    )
  ) +
    ggplot2::geom_jitter(
      width = 0.15,
      height = 0,
      alpha = 0.7,
      size = 2.5
    ) +
    ggplot2::geom_point(
      data = best_pts,
      ggplot2::aes(x = model, y = mean_f1),
      inherit.aes = FALSE,
      shape = 21,
      size = 5,
      stroke = 1.2,
      fill = NA,
      color = "black"
    )

  if (!is.null(interhuman_df)) {
    interhuman_plot_df <- interhuman_df |>
      tidyr::crossing(
        model = factor(
          c("StarDist", "Cellpose-SAM", "microSAM"),
          levels = c("StarDist", "Cellpose-SAM", "microSAM")
        )
      ) |>
      dplyr::mutate(
        dataset = factor(dataset, levels = names(dataset_map))
      )

    p_combined <- p_combined +
      ggplot2::geom_point(
        data = interhuman_plot_df,
        ggplot2::aes(x = model, y = interhuman_f1),
        inherit.aes = FALSE,
        shape = 95,
        size = 10,
        color = "black"
      ) +
      ggplot2::geom_text(
        data = interhuman_plot_df,
        ggplot2::aes(
          x = model,
          y = interhuman_f1,
          label = sprintf("%.2f", interhuman_f1)
        ),
        inherit.aes = FALSE,
        nudge_x = 0.18,
        size = 3
      )
  }

  p_combined +
    ggplot2::facet_wrap(
      ~dataset,
      nrow = 1,
      labeller = ggplot2::as_labeller(dataset_map)
    ) +
    ggplot2::scale_color_manual(values = color_vals) +
    ggplot2::scale_shape_manual(
      values = c(
        "2D_versatile_fluo" = 16,
        "2D_paper_dsb2018" = 17,
        "Cellpose-SAM" = 15,
        "microSAM" = 18
      ),
      drop = TRUE
    ) +
    ggplot2::scale_y_continuous(
      limits = y_limits,
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Mean F1 per parameter combination",
      color = "Relative scale",
      shape = "Model / pretrained model"
    ) +
    theme(
      axis.text.x = ggplot2::element_text(
        angle = -30,
        hjust = 0,
        vjust = 1
      )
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

stardist_res <- summarise_and_get_best_run_df(stardist_inf, run_cols = c( "pretrained_model", "normalize_low", "normalize_high", "rel_scale", "stardist_base_scale", "effective_scale", "nms_thresh", "prob_thresh", "stardist_avg_diameter", "estimated_dataset_diameter", "crop_to_cht_bbox", "cht_bbox_halo", "dataset" ) )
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

test_inf_cp_sd_combined <- plot_run_summary_jitter_facet_model(
  stardist_summary = stardist_summary,
  cellpose_summary = cellpose_sam_summary,
  microsam_summary = ms_summary,
  dataset_map = inf_dataset_map,
  y_limits = metric_y_limits,
  palette_name = scale_palette_name,
  interhuman_df = interhuman_vals
)

make_f1_boxplot_multi <- function(
    model_list,
    method_label_map,
    method_color_map,
    short_dataset_map,
    source_order = NULL,
    highlight_median = TRUE,
    median_color = "black",
    median_size = 4.8,
    median_stroke = 1.2,
    jitter_width = 0.15,
    print_median_rows = TRUE
) {

  jit <- ggplot2::position_jitter(
    width = jitter_width,
    height = 0,
    seed = 1
  )

  # -----------------------------
  # Interhuman rows
  # -----------------------------
  ihm <- full_img_ns_met_df |>
    dplyr::filter(method == "interhuman") |>
    dplyr::mutate(
      plot_method = "interhuman",
      source = dataset
    )

  model_df <- purrr::imap_dfr(model_list, function(df, method_nm) {
    df |>
      dplyr::group_by(dataset, file) |>
      dplyr::summarise(
        tp = sum(tp, na.rm = TRUE),
        fp = sum(fp, na.rm = TRUE),
        fn = sum(fn, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        method = method_nm,
        plot_method = method_nm,
        source = dataset,
        precision = dplyr::if_else(tp + fp == 0, 0, tp / (tp + fp)),
        recall = dplyr::if_else(tp + fn == 0, 0, tp / (tp + fn)),
        f1 = dplyr::if_else(
          precision + recall == 0,
          0,
          2 * precision * recall / (precision + recall)
        )
      )
  })

  select_cols <- intersect(names(ihm), names(model_df))

  combined_df <- dplyr::bind_rows(
    ihm |> dplyr::select(dplyr::all_of(select_cols)),
    model_df |> dplyr::select(dplyr::all_of(select_cols))
  )

  if (!is.null(source_order)) {
    present_source_order <- intersect(source_order, unique(combined_df$source))

    combined_df <- combined_df |>
      dplyr::mutate(
        source = factor(source, levels = present_source_order),
        dataset = factor(dataset, levels = present_source_order)
      )
  }

  method_order <- c("interhuman", names(model_list))

  combined_df <- combined_df |>
    dplyr::mutate(
      plot_method = factor(plot_method, levels = method_order),
      method = factor(method, levels = method_order)
    )

  x_labels <- stats::setNames(method_order, method_order)
  x_labels["interhuman"] <- "Interhuman"

  for (nm in names(model_list)) {
    x_labels[nm] <- dplyr::recode(
      nm,
      !!!method_label_map,
      .default = nm
    )
  }

  median_df <- combined_df |>
    dplyr::filter(plot_method != "interhuman") |>
    dplyr::group_by(source, plot_method) |>
    dplyr::mutate(
      median_f1 = stats::median(f1, na.rm = TRUE),
      median_dist = abs(f1 - median_f1)
    ) |>
    dplyr::slice_min(
      order_by = median_dist,
      n = 1,
      with_ties = FALSE
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(method == "stardist")

  if (print_median_rows) {
    cols_to_show <- intersect(
      c("source", "plot_method", "dataset", "file", "f1", "median_f1"),
      names(median_df)
    )
    print(median_df[, cols_to_show, drop = FALSE])
  }

  ggplot2::ggplot(
    combined_df,
    ggplot2::aes(
      x = plot_method,
      y = f1,
      fill = method,
      color = method
    )
  ) +
    ggplot2::geom_boxplot(
      width = 0.18,
      outlier.shape = NA,
      alpha = 0.25,
      linewidth = 0.3,
      colour = "black"
    ) +
    ggplot2::geom_point(
      stroke = 0.3,
      alpha = 0.6,
      size = 3,
      position = jit
    ) +
    {
      if (highlight_median) {
        ggplot2::geom_point(
          data = median_df,
          ggplot2::aes(x = plot_method, y = f1),
          inherit.aes = FALSE,
          shape = 21,
          fill = NA,
          colour = median_color,
          stroke = median_stroke,
          size = median_size,
          position = jit
        )
      }
    } +
    ggplot2::scale_x_discrete(
      labels = x_labels,
      drop = TRUE
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::scale_fill_manual(
      values = method_color_map,
      drop = TRUE
    ) +
    ggplot2::scale_color_manual(
      values = method_color_map,
      drop = TRUE
    ) +
    ggplot2::facet_wrap(
      ~source,
      nrow = 1,
      labeller = ggplot2::as_labeller(short_dataset_map)
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Per-img F1 at IoU 0.5",
      fill = NULL,
      color = NULL
    ) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = -30,
        hjust = 0,
        vjust = 1
      ),
      strip.text = ggplot2::element_text(),
      legend.position = "none"
    )
}

plot_best_inf_cp_sd <- make_f1_boxplot_multi(
  model_list = list(
    stardist = stardist_inf_best,
    cellpose_sam = cellpose_inf_best
  ),
  method_label_map = method_label_map,
  method_color_map = method_color_map,
  short_dataset_map = inf_dataset_map,
  source_order = inf_dataset_order
)

stardist_tested_values <- stardist_summary |>
  dplyr::filter(dataset %in% inf_dataset_order) |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(
    pretrained_model = paste(sort(unique(pretrained_model)), collapse = ", "),
    rel_scale = paste(sort(unique(rel_scale)), collapse = ", "),
    normalize_low = paste(sort(unique(normalize_low)), collapse = ", "),
    normalize_high = paste(sort(unique(normalize_high)), collapse = ", "),
    nms_thresh = paste(sort(unique(nms_thresh)), collapse = ", "),
    prob_thresh = paste(sort(unique(prob_thresh)), collapse = ", "),
    n_param_combos = dplyr::n(),
    .groups = "drop"
  )

cellpose_tested_values <- cellpose_sam_summary |>
  dplyr::filter(dataset %in% inf_dataset_order) |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(
    rel_scale = paste(sort(unique(rel_scale)), collapse = ", "),
    flow_threshold = paste(sort(unique(flow_threshold)), collapse = ", "),
    cellprob_threshold = paste(sort(unique(cellprob_threshold)), collapse = ", "),
    niter = paste(sort(unique(niter)), collapse = ", "),
    n_param_combos = dplyr::n(),
    .groups = "drop"
  )

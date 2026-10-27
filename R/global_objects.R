# Objects consumed by more than one script in R/figs/staging/ (including
# cases where the originating script needs the object for its own figure
# *and* a sibling script needs it too). Centralizing these here avoids
# duplicate computation and avoids relying on objects leaking between
# sibling `source(..., local = TRUE)` calls inside fig/table composition
# functions. Sourced from R/globals.R, after the color/label maps and
# dataset-order vectors it depends on are defined there.

# ---- used by f1_across_variants_upd.R's deliverable plot and by
#      latency_sgl_img_f1_scatter.R (left as-is; see comment there) ----

variant_metrics_tbl_noscale <- full_img_ns_met_df |>
  dplyr::mutate(variant = "no_scale") |>
  dplyr::filter(variant %in% variants, method != "interhuman") |>
  dplyr::mutate(plot_variant = variant)

variant_metrics_tbl_scale <- gen_comp_pw_full_img_met_df |>
  dplyr::filter(variant %in% variants, method != "interhuman") |>
  dplyr::mutate(plot_variant = variant)

shared_cols <- intersect(
  names(variant_metrics_tbl_scale),
  names(variant_metrics_tbl_noscale)
)

variant_metrics_tbl <- dplyr::bind_rows(
  variant_metrics_tbl_scale |> dplyr::select(dplyr::all_of(shared_cols)),
  variant_metrics_tbl_noscale |> dplyr::select(dplyr::all_of(shared_cols))
)

interhuman_metrics_tbl <- gen_comp_pw_full_img_met_df |>
  dplyr::filter(method == "interhuman") |>
  dplyr::mutate(
    plot_variant = "interhuman",
    method = "interhuman"
  )

own_method_metrics_tbl <- best_current_own_runs |>
  dplyr::mutate(
    plot_variant = "own_method",
    method = "own_method"
  )

plot_metrics_tbl <- dplyr::bind_rows(
  interhuman_metrics_tbl,
  own_method_metrics_tbl,
  variant_metrics_tbl
) |>
  dplyr::select(file, method, dataset, plot_variant, f1) |>
  dplyr::mutate(
    method = factor(
      method,
      levels = c(
        "interhuman",
        "own_method",
        setdiff(intersect(method_order, unique(method)), c("interhuman", "own_method"))
      )
    ),
    dataset = factor(dataset, levels = intersect(dataset_order, unique(dataset))),
    plot_variant = factor(plot_variant, levels = c("interhuman", "own_method", variants))
  )

rm(
  variant_metrics_tbl_noscale, shared_cols,
  variant_metrics_tbl, interhuman_metrics_tbl, own_method_metrics_tbl
)

# ---- used by sup_latency_throughput_tbl.R's own tables and by
#      latency_sgl_img_f1_scatter.R (left as-is; see comment there) ----

best_gen_sgl_img_latency_df <- gen_latency_throughput_dervied_obj |>
  dplyr::filter(comparison_dir == "main") |>
  dplyr::group_by(strategy, dataset_name, input_scope) |>
  dplyr::slice_min(ms_per_full_img_equiv, n = 1)

## batch_size - 16 were ran with only allowing for one root at time
best_own_method_throughput <- own_method_latency_df |>
  dplyr::mutate(
    input_scope = tolower(trimws(as.character(input_scope))),
    batch_size = suppressWarnings(as.numeric(batch_size))
  ) |>
  dplyr::group_by(strategy, dataset_name, input_scope) |>
  dplyr::slice_min(ms_per_full_img_equiv, n = 1) |>
  dplyr::ungroup()

best_gen_throughput_df <- gen_latency_throughput_dervied_obj |>
  dplyr::filter(comparison_dir == "throughput") |>
  dplyr::group_by(strategy, dataset_name, input_scope) |>
  dplyr::slice_min(ms_per_full_img_equiv, n = 1) |>
  dplyr::ungroup()

# ---- used by generalist_inference.R's own deliverable plot, and by
#      generalist_inf_best.R / sup_generalist_inf.R ----

inf_dataset_map <- c(
  keyence = "Keyence",
  chem_screen = "Opera Phenix\n(Cropped to CHT)"
)

inf_dataset_order <- names(inf_dataset_map)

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

# ---- used by gpu_combined_cost_barplot.R's hspc_cost_summary ----

rt_summary_gen_swp <- gen_comp_pw_full_img_rt_df |>
  dplyr::group_by(method, variant, dataset) |>
  dplyr::summarise(
    total_epoch_seconds = sum(epoch_seconds, na.rm = TRUE),
    gpu_gb_seconds = sum(gpu_vram_peak_gb * epoch_seconds, na.rm = TRUE),
    gpu_gb_hours = gpu_gb_seconds / 3600,
    mean_gpu_vram_gb_weighted = gpu_gb_seconds / total_epoch_seconds,
    mean_train_param = mean(trainable_parameters, na.rm = TRUE),
    .groups = "drop"
  )

met_summary_gen_swp <- gen_comp_pw_full_img_met_df |>
  dplyr::filter(method != "interhuman") |>
  dplyr::group_by(method, variant, dataset) |>
  dplyr::summarise(
    mean_f1 = mean(f1, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    rt_summary_gen_swp,
    by = c("method", "variant", "dataset")
  )

best_own_model_rt <- own_hspc_runtime_all |>
  dplyr::filter(best_json_path %in% best_json_path_per_dataset) |>
  dplyr::mutate(method = "own_method") |>
  dplyr::group_by(method, variant, dataset) |>
  dplyr::summarise(
    total_epoch_seconds = sum(epoch_seconds, na.rm = TRUE),
    gpu_gb_seconds = sum(gpu_vram_peak_gb * epoch_seconds, na.rm = TRUE),
    gpu_gb_hours = gpu_gb_seconds / 3600,
    mean_gpu_vram_gb_weighted = gpu_gb_seconds / total_epoch_seconds,
    mean_train_param = mean(trainable_parameters, na.rm = TRUE),
    .groups = "drop"
  )

own_met_summary <- best_current_own_runs |>
  dplyr::mutate(method = "own_method") |>
  dplyr::filter(method != "interhuman") |>
  dplyr::group_by(method, variant, dataset) |>
  dplyr::summarise(
    mean_f1 = mean(f1, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    best_own_model_rt,
    by = c("method", "variant", "dataset")
  )

rm(rt_summary_gen_swp, best_own_model_rt)

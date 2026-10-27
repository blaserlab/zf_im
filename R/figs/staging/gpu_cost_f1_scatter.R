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


met_summary <- dplyr::bind_rows(
  own_met_summary,
  met_summary_gen_swp
) |>
  dplyr::mutate(
    dataset = factor(dataset, levels = c("chem_screen", "keyence", "combined"))
  )

# Compute per-method baseline (v1 F1) to size by improvement
met_summary <- met_summary |>
  dplyr::group_by(method, dataset) |>
  dplyr::mutate(baseline_f1 = min(mean_f1),
                delta_f1    = mean_f1 - baseline_f1) |>
  dplyr::ungroup()

# train_cost_f1 and variant_legend (below) are not consumed by any other
# staging/composition script as of this writing -- candidates for removal,
# pending confirmation they aren't needed for standalone/interactive use.
train_cost_f1 <- ggplot(
  met_summary,
  aes(
    x = gpu_gb_hours,
    y = mean_f1,
    color = method,
    shape = variant
  )
) +
  annotate(
    "rect",
    xmin = 0, xmax = 300,
    ymin = 0.7, ymax = Inf,
    fill = "#BA7517", alpha = 0.07
  ) +
  annotate(
    "text",
    x = 0.01, y = 0.86,
    label = "High F1, low cost",
    hjust = 0, size = 2.8,
    color = "#854F0B"
  ) +
  geom_point(size = 3.5, alpha = 0.85) +
  scale_shape_manual(values=variant_shape_map, labels=variant_label_map) +
  scale_color_manual(
    values = method_color_map,
    labels = method_label_map
  ) +
  labs(
    x = "Peak GPU GB x hours",
    y = "Mean F1 per Param Combo",
    color = "Method"
  ) +
  facet_wrap(~ dataset, labeller = as_labeller(short_dataset_map)) +
  theme(legend.position = "right")

variant_legend_plot <- ggplot(
  met_summary,
  aes(x = variant, y = 1, colour = variant)
) +
  geom_point(size = 3.5) +
  scale_colour_manual(
    values = variant_color_map,
    labels = variant_label_map,
    name = "Preprocess"
  ) +
  theme(
    legend.position = "top"
  )

variant_legend <- cowplot::get_legend(variant_legend_plot)


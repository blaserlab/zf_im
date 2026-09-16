## works but something takes forever to compute...probably some computations on the big dataframe.
## recommend storing those calculations as a new object or just overwriting the original object if not otherwise needed.

cellwise_metrics <- c(
  "roi_id",
  "area_px",
  "equiv_diam_px",
  "centroid_x",
  "centroid_y",
  "r_band",
  "r_outer",
  "nn1_dist_px",
  "nn5_dist_px",
  "roi_med",
  "outer_med",
  "outer_mad",
  "roi_vs_bg_z",
  "edge_g",
  "bg_g",
  "bg_g_mad",
  "S_edge",
  "S_gsnr",
  "S_dI",
  "roi_vs_bg_z"
)

gen_ds_metrics_hash <- c("area_px" = "Area (Px)",
                         "roi_vs_bg_z" = "Cell vs. bg\nintensity z-score"
                         )

median_cell_area_df <- gen_comp_gt_cellwise_df |>
  mutate(roi_vs_bg_z = (roi_med - outer_med) / outer_mad) |>
  separate(
    dataset_id,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) |>
  left_join(gen_ds_membership, by = "dataset") |>
  mutate(
    dataset = factor(dataset, levels = rownames_gen_ds_heatmap)
  ) |>
  filter(!is.na(area_px), is.finite(area_px)) |>
  group_by(dataset) |>
  filter(
    area_px >= quantile(area_px, 0.01),
    area_px <= quantile(area_px, 0.99)
  ) |>
  summarise(
    median_area_px = median(area_px),
    .groups = "drop"
  )

plot_df <- gen_comp_gt_cellwise_df |>
  mutate(roi_vs_bg_z = (roi_med - outer_med) / outer_mad) |>
  separate(
    dataset_id,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) |>
  left_join(gen_ds_membership, by = "dataset") |>
  mutate(
    dataset = factor(dataset, levels = rownames_gen_ds_heatmap)
  ) |>
  pivot_longer(
    cols = all_of(cellwise_metrics),
    names_to = "metric",
    values_to = "value"
  ) |>
  filter(!is.na(value), is.finite(value)) |>
  group_by(metric) |>
  filter(
    value >= quantile(value, 0.01),
    value <= quantile(value, 0.99)
  ) |>
  ungroup()

make_gen_ds_cellwise_plot <- function(metric_choice, y_lab) {
  plot_df |>
    filter(metric == metric_choice) |>
    ggplot(aes(x = dataset, y = value, fill = membership_code)) +
    geom_boxplot(outlier.shape = NA, alpha = 0.5, color = "black") +
    scale_fill_manual(values = gen_ds_pal) +
    theme(plot.margin = margin(r = margin_spacer_right(plot_df$dataset))) +
    gen_ds_patch_theme +
    labs(y = y_lab, x = NULL)
}

gen_ds_area_px <- make_gen_ds_cellwise_plot(
  metric_choice = "area_px",
  y_lab = "Area (Px)"
)

gen_ds_roi_vs_bg_z <- make_gen_ds_cellwise_plot(
  metric_choice = "roi_vs_bg_z",
  y_lab = "Cell vs. background\nintensity z-score"
)

gen_ds_cellwise <- gen_ds_area_px | gen_ds_roi_vs_bg_z

plot_cht_results_multi <- function(
    data_obj,
    metric_lab_map = c(
      cell_detected_frac = "% Cells in\nCHT Pred",
      single_dice = "DICE"
    ),
    y_lab = "Validation image\nmetric value"
) {
  all_df <- data_obj$data
  all_df <- all_df %>%
    mutate(metric = factor(metric, levels = c("single_dice", "cell_detected_frac")))

  mean_df <- data_obj$mean_data

  ggplot() +
    geom_col(
      data = mean_df,
      aes(x = metric, y = mean_value, fill = method),
      alpha = 0.4,
      color = "black",
      width = 0.65
    ) +
    geom_errorbar(
      data = mean_df,
      aes(x = metric, ymin = ymin, ymax = ymax),
      width = 0.15,
      linewidth = 0.4,
      color = "black"
    ) +
    geom_jitter(
      data = all_df,
      aes(x = metric, y = value, fill = method),
      shape = 21,
      color = "black",
      size = 2,
      width = 0.30,
      alpha = 0.8
    ) +
    facet_wrap(~ dataset_label, nrow = 1) +
    labs(
      x = NULL,
      y = y_lab
    ) +
    scale_x_discrete(labels = metric_lab_map) +
    scale_fill_manual(values = method_color_map, labels = method_label_map) +
    scale_colour_manual(values = method_color_map, labels = method_label_map) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = element_blank(),
      strip.text = element_text(face = "plain"),
      axis.title.y.left = element_text(),
      axis.title.y.right = element_blank()
    )
}
cht_seg_plot <- plot_cht_results_multi(chosen_cht_model_val_data)

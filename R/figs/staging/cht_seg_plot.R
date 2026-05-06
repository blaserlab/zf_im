plot_cht_results_multi <- function(
    data_obj,
    metric_lab_map = c(
      cell_detected_frac = "% Cells in\nPred CHT",
      single_dice = "DICE"
    ),
    y_lab = "Score"
) {
  all_df <- data_obj$data
  all_df <- all_df %>%
    mutate(metric = factor(metric, levels = c("single_dice", "cell_detected_frac")))

  mean_df <- data_obj$mean_data

  plot <- ggplot() +
    geom_col(
      data = mean_df,
      aes(x = metric, y = mean_value, fill = method),
      alpha = 0.4,
      color = "black",
      width = 0.8
    ) +
    geom_errorbar(
      data = mean_df,
      aes(x = metric, ymin = ymin, ymax = ymax),
      width = 0.2,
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
    theme_x30 +
    theme(legend.position = "none")
  return(plot)
}
cht_seg_plot <- plot_cht_results_multi(chosen_cht_model_val_data)


f <- chosen_cht_model_val_data$data |>
  distinct(dataset, .keep_all = T)


k <- best_current_own_runs |>
  distinct(best_json_path, .keep_all = T)

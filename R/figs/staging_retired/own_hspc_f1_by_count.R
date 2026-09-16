# source(file.path(getwd(),"/R/figs/staging/own_hspc_boxplot.R"))
#
# make_scatter_and_delta_plots <- function(
#     both,
#     method_label_map,
#     short_dataset_map,
#     source_levels,
#     metrics = "f1",
#     top_metric = NULL
# ) {
#   shape_map <- c(interhuman = 21, model_spec = 21, combined = 22)
#   fill_map <- c(interhuman = "grey65", model_spec = "#0072B2", combined = "#CC79A7")
#   train_levels <- c("interhuman", "model_spec", "combined")
#   breaks <- seq(0, 125, by = 25)
#
#   metric_col_map <- c(f1 = "f1", precision = "ap", recall = "recall")
#   metric_axis_map <- c(f1 = "F1", precision = "Precision", recall = "Recall")
#
#   metrics <- unique(tolower(metrics))
#   metrics <- metrics[metrics %in% names(metric_col_map)]
#   if (length(metrics) == 0) {
#     stop("`metrics` must include at least one of: 'f1', 'precision', 'recall'.")
#   }
#
#   if (is.null(top_metric)) {
#     top_metric <- metrics[1]
#   }
#
#   top_metric <- tolower(top_metric)
#   if (!top_metric %in% metrics) {
#     stop("`top_metric` must be one of the selected `metrics`.")
#   }
#
#   selected_metric_cols <- unname(metric_col_map[metrics])
#   names(selected_metric_cols) <- metrics
#   selected_metric_labels <- metric_axis_map[metrics]
#
#   ih_ref <- both |>
#     dplyr::filter(
#       train_type == "interhuman",
#       !is.na(root_name),
#       !is.na(source),
#       !is.na(average_annotator_count),
#       !is.na(.data[[metric_col_map[top_metric]]])
#     ) |>
#     dplyr::transmute(
#       root_name,
#       source,
#       average_annotator_count,
#       ih_value = .data[[metric_col_map[top_metric]]]
#     ) |>
#     dplyr::distinct()
#
#   plot_df <- both |>
#     dplyr::filter(
#       !is.na(source),
#       !is.na(train_type),
#       train_type %in% train_levels,
#       source %in% source_levels,
#       !is.na(average_annotator_count),
#       !is.na(.data[[metric_col_map[top_metric]]])
#     ) |>
#     dplyr::mutate(
#       train_type = factor(train_type, levels = train_levels),
#       source = factor(source, levels = source_levels),
#       bin_id = cut(
#         average_annotator_count,
#         breaks = breaks,
#         include.lowest = TRUE,
#         right = FALSE,
#         labels = FALSE
#       ),
#       count_bin_mid = breaks[bin_id] + 12.5
#     )
#
#   plot_df_metrics <- plot_df |>
#     dplyr::select(source, train_type, count_bin_mid, dplyr::all_of(selected_metric_cols)) |>
#     tidyr::pivot_longer(
#       cols = dplyr::all_of(unname(selected_metric_cols)),
#       names_to = "metric_col",
#       values_to = "metric_value"
#     ) |>
#     dplyr::mutate(
#       metric = dplyr::case_when(
#         metric_col == "f1" ~ "f1",
#         metric_col == "ap" ~ "precision",
#         metric_col == "recall" ~ "recall",
#         TRUE ~ NA_character_
#       )
#     ) |>
#     dplyr::filter(!is.na(metric))
#
#   plot_df_metrics$metric <- factor(plot_df_metrics$metric, levels = metrics, labels = unname(selected_metric_labels))
#
#   bottom_df <- plot_df_metrics |>
#     dplyr::group_by(source, train_type, count_bin_mid, metric) |>
#     dplyr::summarise(
#       mean_metric = mean(metric_value, na.rm = TRUE),
#       se_metric = sd(metric_value, na.rm = TRUE) / sqrt(dplyr::n()),
#       n = dplyr::n(),
#       .groups = "drop"
#     )
#
#   ih_bin <- bottom_df |>
#     dplyr::filter(train_type == "interhuman") |>
#     dplyr::transmute(source, count_bin_mid, metric, ih_mean_metric = mean_metric)
#
#   seg_df <- plot_df |>
#     dplyr::filter(train_type %in% c("model_spec", "combined")) |>
#     dplyr::left_join(ih_ref, by = c("root_name", "source", "average_annotator_count")) |>
#     dplyr::mutate(
#       top_value = .data[[metric_col_map[top_metric]]],
#       direction = dplyr::case_when(
#         is.na(ih_value) ~ NA_character_,
#         top_value > ih_value ~ "above",
#         top_value < ih_value ~ "below",
#         TRUE ~ "equal"
#       )
#     )
#
#   p_top <- ggplot2::ggplot(
#     plot_df,
#     ggplot2::aes(
#       x = average_annotator_count,
#       y = .data[[metric_col_map[top_metric]]],
#       fill = train_type,
#       shape = train_type
#     )
#   ) +
#     ggplot2::geom_segment(
#       data = seg_df |> dplyr::filter(!is.na(ih_value)),
#       ggplot2::aes(
#         x = average_annotator_count,
#         xend = average_annotator_count,
#         y = ih_value,
#         yend = top_value,
#         colour = direction
#       ),
#       inherit.aes = FALSE,
#       linewidth = 0.5,
#       alpha = 0.8
#     ) +
#     ggplot2::geom_point(
#       colour = "black",
#       stroke = 0.3,
#       alpha = 0.8,
#       size = 3,
#       position = ggplot2::position_jitter(width = 0, height = 0)
#     ) +
#     ggplot2::scale_shape_manual(values = shape_map, labels = method_label_map) +
#     ggplot2::scale_fill_manual(values = fill_map, labels = method_label_map) +
#     ggplot2::scale_colour_manual(
#       name = "Vs human",
#       values = c(above = "#009E73", below = "red4", equal = "grey50"),
#       labels = c(above = "Above human", below = "Below human", equal = "Equal")
#     ) +
#     ggplot2::facet_wrap(~ source, scales = "fixed", labeller = ggplot2::as_labeller(short_dataset_map)) +
#     ggplot2::scale_y_continuous(limits = c(0, 1.05)) +
#     ggplot2::labs(x = NULL, y = paste0(unname(metric_axis_map[top_metric]), " Per Image"), fill = NULL, shape = NULL) +
#     ggplot2::guides(
#       fill = ggplot2::guide_legend(nrow = 1, order = 1),
#       shape = ggplot2::guide_legend(nrow = 1, order = 1),
#       colour = ggplot2::guide_legend(nrow = 1, order = 2)
#     ) +
#     ggplot2::theme(
#       strip.background = ggplot2::element_blank(),
#       legend.position = c(0.98, 0.08),
#       legend.justification = c(1, 0),
#       legend.background = ggplot2::element_rect(fill = scales::alpha("white", 0.8), colour = NA),
#       legend.key = ggplot2::element_rect(fill = NA, colour = NA)
#     )
#
#   delta_bottom_df <- bottom_df |>
#     dplyr::filter(train_type %in% c("model_spec", "combined")) |>
#     dplyr::left_join(ih_bin, by = c("source", "count_bin_mid", "metric")) |>
#     dplyr::mutate(delta_metric = mean_metric - ih_mean_metric)
#
#   p_bottom <- ggplot2::ggplot(
#     delta_bottom_df,
#     ggplot2::aes(x = factor(count_bin_mid), y = delta_metric, fill = train_type)
#   ) +
#     ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
#     ggplot2::geom_col(
#       position = ggplot2::position_dodge(width = 0.8),
#       width = 0.7,
#       colour = "black",
#       linewidth = 0.2
#     ) +
#     ggplot2::scale_fill_manual(values = fill_map, labels = method_label_map) +
#     ggplot2::scale_x_discrete(labels = c("0–25", "25–50", "50–75", "75–100", "100–125")) +
#     ggplot2::labs(
#       x = "Average annotator count",
#       y = if (length(metrics) == 1) {
#         paste0("Δ", unname(selected_metric_labels[1]), " vs\nInterhuman")
#       } else {
#         "ΔMetric vs\nInterhuman"
#       }
#     ) +
#     ggplot2::theme(
#       legend.position = "none",
#     )
#
#   if (length(metrics) == 1) {
#     p_bottom <- p_bottom +
#       ggplot2::facet_wrap(~ source)
#   } else {
#     p_bottom <- p_bottom +
#       ggplot2::facet_grid(metric ~ source, scales = "fixed")
#   }
#
#   list(
#     p_top = p_top,
#     p_bottom = p_bottom,
#     combined = (p_top / p_bottom + patchwork::plot_layout(heights = c(2.5, 1)))
#   )
# }
#
# pple_data <- prepare_interhuman_pipeline_data(full_img_ns_met_df,
#                                               full_pipeline_validation_inst_metrics,
#                                               k_val_roots,
#                                               cs_val_roots
# )
# own_hspc_f1_by_count <- make_scatter_and_delta_plots(pple_data,
#                                                     method_label_map,
#                                                     method_color_map,
#                                                     short_dataset_map,
#                                                     source_order,
#                                                     metrics = "f1"
#                                                     )

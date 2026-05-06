plot_metrics_from_df <- function(
    metrics_df,
    metrics = c("f1", "recall", "ap"),
    color_map = method_color_map,
    label_map = method_label_map,
    metric_map = metric_hash,
    method_order_in = method_order,
    dataset_order_in = dataset_order,
    return_table = FALSE
) {
  dat <- tibble::as_tibble(metrics_df)
  interhuman_for_combined <- dat |>
    dplyr::filter(
      method == "interhuman",
      dataset %in% c("keyence", "chem_screen")
    ) |>
    dplyr::mutate(dataset = "combined")
  dat <- dplyr::bind_rows(dat, interhuman_for_combined)

  needed <- c("method", "dataset", "ap", "recall", "f1")
  missing_cols <- setdiff(needed, names(dat))
  if (length(missing_cols) > 0) {
    stop(
      "plot_metrics_from_df() requires an integrated metrics df with columns: ",
      paste(needed, collapse = ", "),
      ". Missing: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  present_method_order  <- intersect(method_order_in, unique(dat$method))
  present_dataset_order <- intersect(dataset_order_in, unique(dat$dataset))

  metric_levels <- c("ap", "recall", "f1")
  metrics <- intersect(metrics, metric_levels)

  plot_df <- dat %>%
    dplyr::mutate(
      method  = factor(method, levels = present_method_order),
      dataset = factor(dataset, levels = present_dataset_order)
    ) %>%
    tidyr::pivot_longer(
      cols = c(ap, recall, f1),
      names_to = "metric",
      values_to = "value"
    ) %>%
    dplyr::filter(metric %in% metrics) %>%
    dplyr::mutate(metric = factor(metric, levels = metrics))

  if (return_table) {
    return(plot_df)
  }

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = method, y = value, fill = method, colour = method)) +
    ggplot2::geom_violin(trim = TRUE, alpha = 0.2, linewidth = 0.3) +
    ggplot2::geom_boxplot(
      width = 0.18,
      outlier.shape = NA,
      alpha = 0.35,
      linewidth = 0.3,
      fill = NA,
      color = "black"
    ) +
    ggplot2::geom_point(
      ggplot2::aes(fill = method),
      shape = 21,
      colour = "black",
      stroke = 0.35,
      alpha = 0.35,
      size = 1.8,
      position = ggplot2::position_jitter(width = 0.2, height = 0)
    ) +
    ggplot2::scale_x_discrete(labels = label_map, drop = TRUE) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::scale_fill_manual(values = color_map, labels = label_map) +
    ggplot2::scale_colour_manual(values = color_map, labels = label_map) +
    ggplot2::labs(
      x = "Method",
      y = NULL,
      fill = "Method",
      colour = "Method"
    ) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "plain"),
      strip.placement = "outside",
      strip.text.y.left = element_blank(),
      axis.title.y.right = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(
        l = 12,
        r = 2 * margin_spacer_right(plot_df$dataset)
      )
    ) +
    cowplot::panel_border(color = "grey60", size = 0.8)

  n_datasets <- dplyr::n_distinct(plot_df$dataset)

  if (n_datasets > 1) {
    p <- p + ggplot2::facet_grid(
      metric ~ dataset,
      scales = "free_x",
      space = "free_x",
      switch = "y",
      labeller = ggplot2::labeller(
        metric = ggplot2::as_labeller(metric_map),
        dataset = ggplot2::as_labeller(short_dataset_map)
      )
    )
  } else {
    p <- p + ggplot2::facet_wrap(~ metric, labeller = ggplot2::as_labeller(metric_map))
  }

  p
}


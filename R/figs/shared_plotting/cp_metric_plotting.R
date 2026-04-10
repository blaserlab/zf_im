method_order <- c(
  "interhuman", "chem_screen", "keyence", "combined",
  "own_method", "cellpose_sam", "micro_sam", "stardist",
  "stardist_noscale",
  "stardist_50", "stardist_75", "stardist_100"
)

dataset_order = c("chem_screen", "keyence", "combined")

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
      axis.title.y.left = ggplot2::element_text(),
      axis.title.y.right = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(r = 2 * margin_spacer_right(plot_df$dataset))
    )

  n_datasets <- dplyr::n_distinct(plot_df$dataset)

  if (n_datasets > 1) {
    p <- p + ggplot2::facet_grid(
      metric ~ dataset,
      scales = "free_x",
      space = "free_x",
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

plot_delta_from_df <- function(
  metrics_df,
  comparison = "full_img",
  delta_variants = c("cht", "patchwise"),
  delta_label_map = c(
    cht = "CHT - full-img",
    patchwise = "Patchwise - full-img"
  ),
  color_map = c(
    cht = "darkred",
    patchwise = "darkblue"
  ),
  label_map = method_label_map,
  method_order_in = method_order,
  dataset_order_in = dataset_order,
  return_table = FALSE
) {
  dat <- tibble::as_tibble(metrics_df)

  needed <- c("file", "method", "dataset", "variant", "f1")
  missing_cols <- setdiff(needed, names(dat))
  if (length(missing_cols) > 0) {
    stop(
      "plot_delta_from_df() requires an integrated metrics df with columns: ",
      paste(needed, collapse = ", "),
      ". Missing: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  present_method_order  <- intersect(method_order_in, unique(dat$method))
  present_dataset_order <- intersect(dataset_order_in, unique(dat$dataset))
  present_delta_order   <- intersect(delta_variants, unique(dat$variant))

  metric_df <- dat %>%
    dplyr::select(file, method, dataset, variant, f1)

  dupes <- metric_df %>%
    dplyr::count(file, method, dataset, variant) %>%
    dplyr::filter(n > 1)

  if (nrow(dupes) > 0) {
    stop("Non-unique file/method/dataset/variant combinations found in integrated metrics df.")
  }

  wide_df <- metric_df %>%
    tidyr::pivot_wider(
      names_from = variant,
      values_from = f1
    )

  if (!(comparison %in% names(wide_df))) {
    stop("Comparison variant not found after pivoting: ", comparison)
  }

  missing_delta_vars <- setdiff(delta_variants, names(wide_df))
  if (length(missing_delta_vars) > 0) {
    stop(
      "These delta variants were not found after pivoting: ",
      paste(missing_delta_vars, collapse = ", ")
    )
  }

  delta_df <- wide_df %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(delta_variants),
        ~ .x - .data[[comparison]]
      )
    ) %>%
    dplyr::select(file, method, dataset, dplyr::all_of(delta_variants)) %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(delta_variants),
      names_to = "variant",
      values_to = "delta_f1"
    ) %>%
    dplyr::mutate(
      method  = factor(method, levels = present_method_order),
      dataset = factor(dataset, levels = present_dataset_order),
      variant = factor(variant, levels = present_delta_order)
    )

  if (return_table) {
    return(delta_df)
  }

  p <- ggplot2::ggplot(
    delta_df,
    ggplot2::aes(x = method, y = delta_f1, fill = variant, colour = variant)
  ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.35,
      colour = "black"
    ) +
    ggplot2::geom_boxplot(
      position = ggplot2::position_dodge(width = 0.75),
      width = 0.55,
      outlier.shape = NA,
      alpha = 0.35,
      linewidth = 0.3
    ) +
    ggplot2::geom_point(
      position = ggplot2::position_jitterdodge(
        jitter.width = 0.12,
        dodge.width = 0.75
      ),
      alpha = 0.65,
      size = 1.2
    ) +
    ggplot2::scale_x_discrete(labels = label_map, drop = TRUE) +
    ggplot2::scale_fill_manual(values = color_map, labels = delta_label_map, drop = TRUE) +
    ggplot2::scale_colour_manual(values = color_map, labels = delta_label_map, drop = TRUE) +
    ggplot2::labs(
      x = "Method",
      y = bquote(Delta ~ "Per-Image F1 vs." ~ .(comparison)),
      fill = NULL,
      colour = NULL
    ) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "plain"),
      axis.title.y.left = ggplot2::element_text(),
      axis.title.y.right = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(r = 2 * margin_spacer_right(delta_df$dataset))
    )

  n_datasets <- dplyr::n_distinct(delta_df$dataset)

  if (n_datasets > 1) {
    p <- p + ggplot2::facet_grid(
      . ~ dataset,
      scales = "free_x",
      space = "free_x",
      labeller = ggplot2::labeller(
        dataset = ggplot2::as_labeller(short_dataset_map)
      )
    )
  }

  p
}

plot_metrics_from_df (
  metrics_df = full_img_ns_met_df,
  metrics = c("f1"),
  color_map = method_color_map,
  label_map = method_label_map,
  metric_map = metric_hash,
  method_order_in = method_order,
  dataset_order_in = dataset_order,
  return_table = FALSE
)

full_img_recaled_df <- gen_comp_pw_full_img_met_df |>
  filter(variant == "full_img")

plot_metrics_from_df (
    metrics_df = full_img_recaled_df,
    metrics = c("f1"),
    color_map = method_color_map,
    label_map = method_label_map,
    metric_map = metric_hash,
    method_order_in = method_order,
    dataset_order_in = dataset_order,
    return_table = FALSE
)

plot_delta_from_df(
  gen_comp_pw_full_img_met_df,
  comparison = "full_img",
  delta_variants = c("patchwise"),
  delta_label_map = c(
    patchwise = "Patchwise - full-img"
  ),
  color_map = c(
    patchwise = "darkblue"
  ),
  label_map = method_label_map,
  method_order_in = method_order,
  dataset_order_in = dataset_order,
  return_table = FALSE
)

# bwb reviewed

make_unet_latency_decomposition_plot <- function(
    latency_f1_component_df,
    short_dataset_map,
    dataset_order = c("keyence", "chem_screen", "combined"),
    y_mode = c("seconds", "percent")
) {
  y_mode <- match.arg(y_mode)

  component_order <- c(
    "CHT segmentation",
    "CHT preprocessing",
    "HSPC segmentation"
  )

  component_label_map <- c(
    "CHT segmentation" = "CHT Seg",
    "CHT preprocessing" = "Rot + Crop",
    "HSPC segmentation" = "HSPC Seg"
  )

  component_color_map <- c(
    "CHT segmentation" = "#611A3F",
    "CHT preprocessing" = "#B54076",
    "HSPC segmentation" = "#CC79A7"
  )

  plot_df <- latency_f1_component_df |>
    dplyr::filter(
      strategy == "own_method",
      dataset_name %in% dataset_order,
      latency_component %in% component_order,
      !is.na(component_latency_s),
      component_latency_s > 0
    ) |>
    dplyr::group_by(dataset_name, latency_component) |>
    dplyr::summarise(
      component_latency_s = sum(component_latency_s),
      .groups = "drop"
    ) |>
    dplyr::group_by(dataset_name) |>
    dplyr::mutate(
      total_latency_s = sum(component_latency_s),
      latency_share_pct = 100 * component_latency_s / total_latency_s
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      y_value = if (y_mode == "seconds") {
        component_latency_s
      } else {
        latency_share_pct
      },
      dataset_name = factor(dataset_name, levels = dataset_order),
      latency_component = factor(latency_component, levels = component_order)
    )

  y_lab <- if (y_mode == "seconds") {
    "Latency per full-image (s)"
  } else {
    "Share of U-Net pipeline latency (%)"
  }

  y_scale <- if (y_mode == "seconds") {
    ggplot2::scale_y_continuous(
      labels = scales::label_number(),
      expand = ggplot2::expansion(mult = c(0.02, 0.08))
    )
  } else {
    ggplot2::scale_y_continuous(
      labels = ~ paste0(scales::number(.x, accuracy = 1), "%"),
      limits = c(0, 100),
      expand = ggplot2::expansion(mult = c(0, 0.06))
    )
  }

  ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = dataset_name,
      y = y_value,
      fill = latency_component
    )
  ) +
    ggplot2::geom_col(
      width = 0.6,
      color = "black",
      linewidth = 0.35
    ) +
    y_scale +
    ggplot2::scale_x_discrete(labels = short_dataset_map) +
    ggplot2::scale_fill_manual(
      values = component_color_map,
      breaks = component_order,
      labels = unname(component_label_map[component_order]),
      name = "Component"
    ) +
    ggplot2::labs(
      x = NULL,
      y = y_lab
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(nrow = 1)
    ) +
    theme_x30 +
    ggplot2::theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5)
    ) +
    cowplot::panel_border(color = "grey60", size = 0.8)
}

latency_f1_component_df <- latency_f1_obj$workflow_component_df

unet_latency_decomp_plot <- make_unet_latency_decomposition_plot(
  latency_f1_component_df = latency_f1_obj$workflow_component_df,
  short_dataset_map = short_dataset_map,
  dataset_order = c("keyence", "chem_screen", "combined"),
  y_mode = "seconds"
) + theme_x30

unet_latency_decomp_plot

rm(make_unet_latency_decomposition_plot, latency_f1_component_df)

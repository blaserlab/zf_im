make_unet_latency_decomposition_plot <- function(
    latency_f1_component_df,
    short_dataset_map,
    dataset_order = c("keyence", "combined", "chem_screen"),
    y_mode = c("seconds", "percent"),
    axis_text_size = 7.5,
    legend_text_size = 7.0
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
    "CHT segmentation" = "#611A3F",   # blue
    "CHT preprocessing" = "#B54076",  # orange
    "HSPC segmentation" = "#CC79A7"   # green
  )

  plot_df <- latency_f1_component_df |>
    dplyr::mutate(
      strategy = as.character(strategy),
      dataset_name = as.character(dataset_name),
      latency_component = as.character(latency_component)
    ) |>
    dplyr::filter(
      strategy == "own_method",
      dataset_name %in% dataset_order,
      latency_component %in% component_order,
      !is.na(component_latency_s),
      component_latency_s > 0
    ) |>
    dplyr::group_by(dataset_name, latency_component) |>
    dplyr::summarise(
      component_latency_s = sum(component_latency_s, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(dataset_name) |>
    dplyr::mutate(
      total_latency_s = sum(component_latency_s, na.rm = TRUE),
      latency_share = component_latency_s / total_latency_s,
      latency_share_pct = 100 * latency_share
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      dataset_name = factor(dataset_name, levels = dataset_order),
      latency_component = factor(
        latency_component,
        levels = component_order
      )
    )

  if (y_mode == "seconds") {
    plot_df <- plot_df |>
      dplyr::mutate(
        y_value = component_latency_s
      )
  } else {
    plot_df <- plot_df |>
      dplyr::mutate(
        y_value = latency_share_pct
      )
  }

  if (y_mode == "seconds") {
    y_scale_layer <- ggplot2::scale_y_continuous(
      labels = scales::label_number(),
      expand = ggplot2::expansion(mult = c(0.02, 0.08))
    )

    y_lab <- "End-to-end latency per full-image (s)"
  } else {
    y_scale_layer <- ggplot2::scale_y_continuous(
      labels = function(x) paste0(scales::number(x, accuracy = 1), "%"),
      limits = c(0, 100),
      expand = ggplot2::expansion(mult = c(0.00, 0.06))
    )

    y_lab <- "Share of U-Net pipeline\nlatency (%)"
  }

  base_theme_layer <- if (exists("theme_x30", inherits = TRUE)) {
    get("theme_x30", inherits = TRUE)
  } else {
    ggplot2::theme_classic(base_size = 9)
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
      width = 0.60,
      color = "black",
      linewidth = 0.45
    ) +
    y_scale_layer +
    ggplot2::scale_x_discrete(
      labels = short_dataset_map,
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::scale_fill_manual(
      values = component_color_map,
      breaks = component_order,
      labels = unname(component_label_map[component_order]),
      name = "Component",
      drop = FALSE
    ) +
    ggplot2::labs(
      x = NULL,
      y = y_lab
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        ncol = 1,
        byrow = TRUE
      )
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(
      legend.position = c(0.03, 0.97),
      legend.justification = c(0, 1),
      legend.direction = "vertical",
      legend.title = ggplot2::element_text(
        size = legend_text_size,
        face = "bold"
      ),
      legend.text = ggplot2::element_text(size = legend_text_size),
      legend.key.size = grid::unit(8, "pt"),
      legend.spacing.y = grid::unit(2, "pt"),
      legend.background = ggplot2::element_rect(
        fill = scales::alpha("white", 0.85),
        color = "grey70",
        linewidth = 0.3
      ),
      legend.box.margin = ggplot2::margin(2, 2, 2, 2),

      axis.text.x = ggplot2::element_text(
        size = axis_text_size,
        angle = 0,
        hjust = 0.5
      ),
      axis.text.y = ggplot2::element_text(size = axis_text_size - 0.5),
      axis.title.y = ggplot2::element_text(size = axis_text_size + 0.5),

      plot.margin = ggplot2::margin(
        t = 2,
        r = 20,
        b = 2,
        l = 4,
        unit = "pt"
      )
    ) +
    base_theme_layer +
    cowplot::panel_border(color = "grey60", size = 0.8)
}

latency_f1_component_df <- latency_f1_obj$workflow_component_df

unet_latency_decomp_plot <- make_unet_latency_decomposition_plot(
  latency_f1_component_df = latency_f1_component_df,
  short_dataset_map = short_dataset_map,
  dataset_order = c("keyence", "chem_screen", "combined"),
  y_mode = "seconds"
)

unet_latency_decomp_plot

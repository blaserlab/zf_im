main <- function() {
  # Component order (stack/legend order) is defined by the names of this vector
  component_colors <- c(
    "CHT segmentation" = "#611A3F",
    "CHT preprocessing" = "#B54076",
    "HSPC segmentation" = "#CC79A7"
  )
  dataset_order <- c("keyence", "chem_screen", "combined")

  unet_latency_decomp_plot <- latency_f1_component_df |>
    dplyr::filter(
      strategy == "own_method",
      dataset_name %in% dataset_order,
      latency_component %in% names(component_colors),
      !is.na(component_latency_s),
      component_latency_s > 0
    ) |>
    dplyr::summarise(
      component_latency_s = sum(component_latency_s),
      .by = c(dataset_name, latency_component)
    ) |>
    dplyr::mutate(
      dataset_name = factor(dataset_name, levels = dataset_order),
      latency_component = factor(latency_component, levels = names(component_colors))
    ) |>
    ggplot2::ggplot(
      ggplot2::aes(x = dataset_name, y = component_latency_s, fill = latency_component)
    ) +
    ggplot2::geom_col(width = 0.6, color = "black", linewidth = 0.35) +
    ggplot2::scale_y_continuous(
      labels = scales::label_number(),
      expand = ggplot2::expansion(mult = c(0.02, 0.08))
    ) +
    ggplot2::scale_x_discrete(labels = short_dataset_map) +
    ggplot2::scale_fill_manual(
      values = component_colors,
      breaks = names(component_colors),
      labels = c(
        "CHT segmentation" = "CHT Seg",
        "CHT preprocessing" = "Rot + Crop",
        "HSPC segmentation" = "HSPC Seg"
      ),
      name = "Component"
    ) +
    ggplot2::labs(x = NULL, y = "Latency per full-image (s)") +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1)) +
    theme_x30 +
    ggplot2::theme(
      legend.position = "top",
      legend.direction = "horizontal",
      aspect.ratio = 0.8
    )

  return(unet_latency_decomp_plot)
}

unet_latency_decomp_plot <- main()
unet_latency_decomp_plot

rm(main)

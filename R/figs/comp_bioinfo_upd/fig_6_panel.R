library(patchwork)

latency_f1_scatter_plot_for_combo <-
  latency_f1_scatter_plot +
  ggplot2::theme(
    legend.position = "top",
    plot.margin = ggplot2::margin(
      t = 2, r = 6, b = 2, l = 4, unit = "pt"
    )
  )

unet_latency_decomp_plot_for_combo <-
  unet_latency_decomp_plot +
  ggplot2::theme(
    legend.position = c(0.04, 0.96),
    legend.justification = c(0, 1),
    legend.direction = "vertical",
    plot.margin = ggplot2::margin(
      t = 2, r = 20, b = 2, l = 4, unit = "pt"
    )
  )

latency_combined_plot <-
  latency_f1_scatter_plot_for_combo +
  unet_latency_decomp_plot_for_combo +
  patchwork::plot_layout(
    widths = c(5, 2),
    guides = "keep"
  ) +
  ggplot2::theme(
    plot.tag = ggplot2::element_text(face = "bold", size = 10)
  )

latency_combined_plot

fig_6_panel <- generalist_relative_cost_f1_bar_plot + latency_combined_plot + plot_layout(heights = c(2, 3))

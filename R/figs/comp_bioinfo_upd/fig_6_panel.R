library(patchwork)

fig_6_panel <-
  generalist_relative_cost_bar_log10_value_obj$plot +
  inference_latency_f1_scatter_plot +
  plot_layout(heights = c(2, 3))

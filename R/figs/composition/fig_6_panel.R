make_fig_6 <- function(source_all_figs = TRUE) {

  if (source_all_figs) {
    source("R/figs/staging/gpu_combined_cost_barplot.R", local = TRUE)
    source("R/figs/staging/latency_sgl_img_f1_scatter.R", local = TRUE)
  }
  fig_6_panel <-
    plot_grid(
      gpu_cost_barplot,
      inference_latency_f1_scatter_plot,
      NULL,
      ncol = 1,
      rel_heights = c(1,1,1),
      labels = c("A", "B", ""),
      align = "v",
      axis = "lr"

    )

  mysave(fig_6_panel, w = 7.5, h = 9.75)
}

make_fig_6()

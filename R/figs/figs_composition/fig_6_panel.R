make_fig_6 <- function(source_all_figs = TRUE) {
  source_all_figs <- TRUE

  if (source_all_figs) {
    source("R/figs/staging/f1_across_variants_upd.R", local = TRUE)
    source("R/figs/staging/gpu_cost_f1_scatter.R", local = TRUE)
    source("R/figs/staging/gpu_combined_cost_barplot.R", local = TRUE)
    source("R/figs/staging/sup_latency_throughput_tbl.R", local = TRUE)
    source("R/figs/staging/latency_sgl_img_f1_scatter.R", local = TRUE)
  }

  fig_6_panel <-
    all_methods_absolute_log10_cost_obj$plot +
    inference_latency_f1_scatter_plot +
    plot_layout(heights = c(2, 3))

  mysave(fig_6_panel, w = 7, h = 5)
}

make_fig_6()

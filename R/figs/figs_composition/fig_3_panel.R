make_fig_3 <- function(source_all_figs = TRUE) {
  source_all_figs <- TRUE

  if (source_all_figs) {
    source("R/figs/staging/cht_seg_plot.R", local = TRUE)
    source("R/figs/staging/own_hspc_boxplot.R", local = TRUE)
    source("R/figs/staging/count_cor_scatter.R", local = TRUE)
  }

  fig_3_panel <- (
    cht_seg_plot | own_hspc_boxplot | count_cor_scatter
  ) +
    plot_layout(widths = c(2.1, 1, 4.1))

  mysave(fig_3_panel, w = 7, h = 3.5)
}

make_fig_3()

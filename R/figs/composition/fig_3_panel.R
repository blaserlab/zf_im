make_fig_3 <- function(source_all_figs = TRUE) {

  if (source_all_figs) {
    source("R/figs/staging/cht_seg_plot.R", local = TRUE)
    source("R/figs/staging/own_hspc_boxplot.R", local = TRUE)
    source("R/figs/staging/count_cor_scatter.R", local = TRUE)
  }

  left_col <- align_plots(
    cht_seg_plot,
    count_cor_scatter,
    align = "v",
    axis = "l"
  )

  top <- plot_grid(
    NULL,
    labels = "A"
  )

  mid <- plot_grid(
    left_col[[1]],
    own_hspc_boxplot + theme(plot.margin = margin(l = 20, r = 10)),
    align = "h",
    axis = "b",
    rel_widths = c(1,1),
    labels = c("B", "C")
  )

  bot <- plot_grid(
    left_col[[2]],
    NULL,
    ncol = 2,
    labels = c("D", ""),
    rel_widths = c(3,1)

  )

  fig_3_panel <- plot_grid(
    top,
    mid,
    bot,
    nrow = 3,
    rel_heights = c(2, 1.75, 1.75)
  )

  mysave(fig_3_panel, w = 7.5, h = 9.75)
}

make_fig_3()

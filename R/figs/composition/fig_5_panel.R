make_fig_5 <- function(source_all_figs = TRUE) {

  if (source_all_figs) {
    source("R/figs/staging/normalize_treatment_counts.R", local = TRUE)
    source("R/figs/staging/none_start_uw_ablation_plot.R", local = TRUE)
  }

  fig_5_panel <- plot_grid(
    ibrutinib_drc_res$plot,
    NULL,
    none_start_uw_ablation_plot,
    NULL,
    NULL,
    NULL,
    ncol = 2,
    rel_widths = c(1.5, 2),
    rel_heights = c(1,1,1),
    labels = c("A", "B", "C", "", "D", ""),
    align = "vh",
    axis = "lb"
  )


  mysave(fig_5_panel, w = 7.5, h = 9.75)
}

make_fig_5()

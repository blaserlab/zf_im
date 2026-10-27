make_fig_5 <- function(source_all_figs = TRUE) {
  source_all_figs <- TRUE

  if (source_all_figs) {
    source("R/figs/helper_fxns/by_n_train_gfp_uw.R", local = TRUE)
    source("R/figs/staging/normalize_treatment_counts.R", local = TRUE)
    source("R/figs/staging/none_start_uw_ablation_plot.R", local = TRUE)
  }

  fig_5_panel <- ibrutinib_simple_plot + none_start_uw_ablation_plot +
    plot_layout(
      design = "
      AA
      B#
      ",
      widths = c(1.5, 1.5),
      heights = c(3, 3)
    )

  mysave(fig_5_panel, w = 3, h = 6)
}

make_fig_5()

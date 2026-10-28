make_fig_2 <- function(source_all_figs = TRUE) {

  ## sourcing locally
  source_all_figs <- TRUE
  if (source_all_figs) {
    source("R/figs/staging/generalist_inference.R", local = TRUE)
    source("R/figs/staging/generalist_inf_best.R", local = TRUE)
    source("R/figs/staging/f1_comp_full_img_rescale_faceted.R", local = TRUE)
  }

  left_column <- align_plots(
      generalist_inf_allpoints,
      generalist_inf_best_vertical,
      align = "v",
      axis = "l"
  )

  top_row <-
    plot_grid(
      left_column[[1]],
      NULL,
      ncol = 2,
      labels = c("A", ""))

  middle_top <-
    plot_grid(
      left_column[[2]],
      NULL,
      ncol = 2,
      labels = c("B", "")
    )

  middle_bot <-
    plot_grid(
      NULL,
      labels = "C"
    )

  bottom_row <-
    plot_grid(
      f1_comp_fullimg_rescale_faceted_simple,
      labels = "D"
    )

  fig_2_panel <-
    plot_grid(
      top_row,
      middle_top,
      middle_bot,
      bottom_row,
      ncol = 1,
      rel_heights = c(1,1,1,1)
    )

  mysave(fig_2_panel, w = 7.5, h = 9.75)
}
make_fig_2()


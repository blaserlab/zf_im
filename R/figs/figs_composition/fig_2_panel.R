make_fig_2 <- function(source_all_figs = TRUE) {

  ## sourcing locally
  source_all_figs <- TRUE
  if (source_all_figs) {
    source("R/figs/staging/generalist_inference.R", local = TRUE)
    source("R/figs/staging/generalist_inf_best.R", local = TRUE)
    source("R/figs/staging/f1_comp_full_img_rescale_faceted.R", local = TRUE)
  }
  top_row <-
    generalist_inf_allpoints |
    generalist_inf_best_vertical

  fig_2_panel <-
    top_row /
    patchwork::plot_spacer() /
    patchwork::free(f1_comp_fullimg_rescale_faceted_simple) +
    patchwork::plot_layout(heights = c(1.75, 2.5, 2.75))

  mysave(fig_2_panel, w = 7, h = 7)
}
make_fig_2()

main <- function() {

  source("<a file>", local = TRUE)

  top_row <-
    generalist_inf_allpoints |
    generalist_inf_best_vertical

  fig_2_panel <-
    top_row /
    patchwork::plot_spacer() /
    patchwork::free(f1_comp_fullimg_rescale_faceted_simple) +
    patchwork::plot_layout(heights = c(1.75, 2.5, 2.75))

  scale_levels <- c("Native", "0.25×", "0.50×", "0.75×", "1.0×", "1.5×")

  rescaled_levels <- setdiff(scale_levels, "Native")

  rescaled_cols <- RColorBrewer::brewer.pal(n = max(3, length(rescaled_levels)), name = palette_name)[seq_along(rescaled_levels)]

  fill_vals <- c("Native" = "#BDBDBD",
                 stats::setNames(rescaled_cols, rescaled_levels))
  mysave(fig1)
}
main()

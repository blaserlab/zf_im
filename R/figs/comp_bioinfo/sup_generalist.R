sup_generalist <-
  generalist_inf_combo_horizontal /
  generalist_inf_best /
  patchwork::plot_spacer() /
  f1_across_variants +
  patchwork::plot_layout(
    ncol = 1,
    heights = c(1, 1, 3, 3.5),
  )


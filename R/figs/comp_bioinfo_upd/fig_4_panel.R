fig_4_panel <- patchwork::wrap_plots(
  patchwork::wrap_elements(gen_ds_heatmap_metrics_gg),
  f1_across_variants_upd,
  ncol = 1,
  heights = c(3, 2.5)
)

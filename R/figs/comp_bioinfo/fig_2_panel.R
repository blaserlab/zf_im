fig_2_panel <- patchwork::wrap_plots(
  patchwork::wrap_elements(gen_ds_heatmap_metrics_gg),
  f1_selected_method_comparison,
  ncol = 1,
  heights = c(3, 1)
)

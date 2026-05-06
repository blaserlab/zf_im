set_powerpoint_theme()

ht_grob <- grid::grid.grabExpr(draw(gen_ds_heatmap_large))
ht_patch <- patchwork::wrap_elements(full = ht_grob)
lgd_grob2 <- grid::grid.grabExpr(ComplexHeatmap::draw(lgd))
lgd_patch <- patchwork::wrap_elements(full = lgd_grob2)

heatmap_t  <- ds_colormap| lgd_patch
gen_ds_heatmap <- right_t / ht_patch +
  patchwork::plot_layout(heights = c(1, 6))


save_named_fig_objects(
  figs = "R/figs/poster/gen_ds_heatmap.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 8,
  height = 10
)



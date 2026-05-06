set_powerpoint_theme()
gen_ds_boxplot <-
  (gen_ds_bg_fg + gen_ds_patch_theme_pptx) |
  (gen_ds_area_px + gen_ds_patch_theme_pptx) |
  (gen_ds_roi_vs_bg_z + gen_ds_patch_theme_pptx +
   theme(plot.margin = margin(5.5, 30, 5.5, 5.5)))

save_named_fig_objects(
  figs = "R/figs/poster/gen_ds_boxplot.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 12,
  height = 6
)

# ht_grob <- grid::grid.grabExpr(draw(gen_ds_heatmap))
# ht_patch <- patchwork::wrap_elements(full = ht_grob)
# lgd_grob2 <- grid::grid.grabExpr(ComplexHeatmap::draw(lgd))
# lgd_patch <- patchwork::wrap_elements(full = lgd_grob2)
#
# right_t  <- ds_colormap| lgd_patch +
#   patchwork::plot_layout(widths = c(4, 1))
#
# right_full <- right_t / ht_patch +
#   patchwork::plot_layout(heights = c(1, 3))
#
# left_full <- gen_ds_cellwise / (gen_ds_bg_fg | own_db_cell_count_violin)
#
# full_top <- (left_full | patchwork::plot_spacer() | right_full) +
#   patchwork::plot_layout(widths = c(4, 0.15, 3.5))
#
# fig_2_panel <-
#   f1_comp_fullimg_no_scale /
#   patchwork::free(full_top) /
#   f1_comp_fullimg_rescale +
#   patchwork::plot_layout(
#     heights = c(1.75, 5, 1.75),
#     guides = "collect"
#   )
#

set_powerpoint_theme()

cht_results <- own_db_hw_scatter | (cht_seg_plot+  theme(
  axis.title = element_text(size = 16),
  axis.text  = element_text(size = 14),
  axis.text.x = element_text(size = 12, angle = -30, hjust = 0),
  strip.text = element_text(size = 14),
  plot.margin = margin(t = 5, r = 30, b = 5, l = 5)
)
)

save_named_fig_objects(
  figs = "R/figs/poster/cht_results.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 10,
  height = 5
)

# fig_3_top_tight <- (
#    |
#     inst_seg_comp
# ) +
#   patchwork::plot_layout(widths = c(1, 1.5, 1.5)) &
#   theme(
#     strip.text = element_text(size = 8, lineheight = 0.9),
#     strip.text.x = element_text(size = 8, lineheight = 0.9),
#     strip.text.y = element_text(size = 8),
#     panel.spacing = unit(0.15, "lines"),
#     plot.margin = margin(0, 0, -4, 0)
#   )
#
# pipeline_results_tight <- pipeline_results &
#   theme(
#     panel.spacing = unit(0.15, "lines"),
#     plot.margin = margin(-4, 0, 0, 0)
#   )
#
# fig_3_top_tight2 <- fig_3_top_tight &
#   theme(
#     plot.margin = margin(t = 0, r = 0, b = -10, l = 0)
#   )
#
# pipeline_results_tight2 <- pipeline_results_tight &
#   theme(
#     plot.margin = margin(t = -10, r = 0, b = 0, l = 0)
#   )
#
# fig_3_panel <- (fig_3_top_tight2 / pipeline_results_tight2) +
#   patchwork::plot_layout(heights = c(1, 2))

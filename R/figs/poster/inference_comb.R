set_powerpoint_theme()

inference_comb <- (
  p_stardist | plot_sd_best
) / plot_spacer() / (
  p_cellpose | plot_cp_best
) +
  plot_layout(heights = c(1, 0.3, 1), widths = c(1, 2), guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.box.just = "left",
    legend.justification = "left",
    legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
    legend.spacing.x = unit(2, "pt"),
    legend.spacing.y = unit(0, "pt"),
    legend.key.width = unit(8, "pt"),
    legend.key.height = unit(6, "pt"),
    legend.text = element_text(margin = margin(r = 1, l = 1)),
    legend.title = element_text(margin = margin(r = 2))
  ) &
  guides(
    fill = guide_legend(ncol = 1),
    shape = guide_legend(ncol = 1)
    )

save_named_fig_objects(
  figs = "R/figs/poster/inference_comb.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 10,
  height = 7
)

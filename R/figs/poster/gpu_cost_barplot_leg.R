set_powerpoint_theme()

gpu_cost_barplot_leg <- gpu_cost_barplot + theme(legend.position = "bottom")

save_named_fig_objects(
  figs = "R/figs/poster/gpu_cost_barplot_leg.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 12,
  height = 4
)

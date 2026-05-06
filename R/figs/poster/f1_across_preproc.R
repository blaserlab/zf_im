set_powerpoint_theme()

f1_across_preproc <- f1_across_variants + theme(plot.margin = margin(5.5, 30, 5.5, 5.5))
save_named_fig_objects(
  figs = "R/figs/poster/f1_across_preproc.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 12,
  height = 5
)

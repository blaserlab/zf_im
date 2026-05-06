set_powerpoint_theme()

inst_seg_comparision <- (inst_seg_comp + gen_ds_patch_theme_pptx)

save_named_fig_objects(
  figs = "R/figs/poster/inst_seg_comparision.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 6,
  height = 6
)

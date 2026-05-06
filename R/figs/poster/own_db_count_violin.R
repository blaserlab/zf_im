set_powerpoint_theme()

own_db_count_violin <- own_db_cell_count_violin +
  theme(
    axis.text.x = element_text(
      size = 14,
      angle = 0,
      hjust = 0.5,
      vjust = 0.5
    )
  )

save_named_fig_objects(
  figs = "R/figs/poster/own_db_count_violin.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 6,
  height = 8
)

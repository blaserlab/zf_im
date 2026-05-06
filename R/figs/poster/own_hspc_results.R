set_powerpoint_theme()

p1 <- own_hspc_boxplot +
  theme(
    plot.margin = margin(5.5, 0, 5.5, 5.5),
    legend.position = "none"
  )

p2 <- count_cor_scatter +
  theme(
    plot.margin = margin(5.5, 5.5, 5.5, 0),
    legend.position = "bottom"
  )

own_hspc_results <- patchwork::wrap_elements(p1) +
  patchwork::wrap_elements(p2) +
  patchwork::plot_layout(widths = c(1, 2.5))

save_named_fig_objects(
  figs = "R/figs/poster/own_hspc_results.R",
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 12,
  height = 6
)

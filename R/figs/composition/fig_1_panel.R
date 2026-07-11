plot_best_generalist_noleg <- plot_best_generalist +
  guides(
    fill = "none",
    color = "none",
    shape = "none",
    linetype = "none",
    alpha = "none"
  ) +
  theme(legend.position = "none")

test_generalist_inf_combined <- test_generalist_inf_combined +
  guides(
    shape = guide_legend(
      ncol = 2,
      title.position = "top"
    )
  )

fig_1_panel <- wrap_plots(
  test_generalist_inf_combined,
  plot_best_generalist_noleg,
  ncol = 2,
  widths = c(1, 1.5),
  guides = "collect"
) &
  theme(
    legend.position = "bottom",
    legend.justification = "left",
    legend.key.size = unit(9, "pt"),
    plot.margin = margin(5, 20, 5, 5)
  )

facet_small <- theme(  strip.text.x = element_text(size = 8),
                       strip.text.y = element_text(size = 8)
                       )

fig_3_top_tight <- (
  own_db_hw_scatter |
    cht_seg_plot |
    inst_seg_comp
) +
  patchwork::plot_layout(widths = c(1, 1.5, 1.5)) &
  theme(
    strip.text = element_text(size = 8, lineheight = 0.9),
    strip.text.x = element_text(size = 8, lineheight = 0.9),
    strip.text.y = element_text(size = 8),
    panel.spacing = unit(0.15, "lines"),
    plot.margin = margin(0, 0, -4, 0)
  )
fig_3_top_tight2 <- fig_3_top_tight &
  theme(
    plot.margin = margin(t = 0, r = 0, b = -10, l = 0)
  )


p1 <- own_hspc_boxplot +
  theme(
    plot.margin = margin(5.5, 0, 5.5, 5.5),
    legend.position = "none"
  )

p2 <- count_cor_scatter +
  theme(
    plot.margin = margin(5.5, 5.5, 5.5, 0)
    )

own_hspc_results <- patchwork::wrap_elements(p1) +
  patchwork::wrap_elements(p2) +
  patchwork::plot_layout(widths = c(1, 2.5))

fig_3_panel <- (fig_3_top_tight2 / own_hspc_results) +
  patchwork::plot_layout(heights = c(1, 2))

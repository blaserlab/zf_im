# PowerPoint-specific theme helpers and output paths
# output directories
figs_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_pptx_png"
tables_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_pptx_table"
# set the figure device
device <- "png"

powerpoint_fontsize <- 16
powerpoint_theme <-
  theme_cowplot(font_size = powerpoint_fontsize) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 15),
    strip.text = element_text(size = 15),
    legend.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    plot.title = element_text(size = 20, face = "bold"),
    plot.subtitle = element_text(size = 15),
    plot.caption = element_text(size = 13),
    plot.margin = margin(3, 3, 3, 3),
    panel.spacing = unit(0.8, "lines"),
    legend.key.size = unit(1.0, "lines"),
    legend.spacing.y = unit(0.3, "lines"),
    strip.background = element_blank()
  )

set_powerpoint_theme <- function() {
  theme_set(powerpoint_theme)

  update_geom_defaults("point", list(size = 2.3, stroke = 0.35))
  update_geom_defaults("line", list(linewidth = 0.8))
  update_geom_defaults("segment", list(linewidth = 0.8))
  update_geom_defaults("boxplot", list(linewidth = 0.8, outlier.size = 1.6))
  update_geom_defaults("text", list(size = 5))
}

gen_ds_patch_theme <- theme(
  axis.text.x = element_text(size = 6.5, angle = -45, hjust = 0, vjust = 1),
  legend.position = "none",
)

gen_ds_patch_theme_pptx <- theme(
  axis.text.x = element_text(size = 13, angle = -45, hjust = 0, vjust = 1),
  axis.text = element_text(size = 14),
  legend.position = "none",
  line = element_line(linewidth = 0.6),
  rect = element_rect(linewidth = 0.6)
)

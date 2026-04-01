## works but not sure if this needs to be its own plot

ds_pal_plot <- gen_ds_pal[c(
  "keyence",
  "chem_screen",
  "micro+cellpose+stardist",
  "micro+cellpose",
  "micro_sam"
)]

ds_colormap <- tibble(
  fill_key = factor(names(ds_pal_plot), levels = names(ds_pal_plot)),
  row = rev(seq_along(ds_pal_plot))
) |>
  ggplot() +
  geom_text(
    aes(x = 1, y = row, label = fill_key),
    hjust = 0,
    size = 6 / .pt,
    fontface = "bold"
  ) +
  geom_tile(
    aes(x = 2.2, y = row, fill = fill_key),
    width = 0.22,
    height = 0.5,
    color = "black",
    linewidth = 0.25
  ) +
  annotate(
    "text",
    x = 1, y = length(ds_pal_plot) + 0.6,
    label = "Model trained on",
    fontface = "bold",
    hjust = 0,
    size = 6 / .pt
  ) +
  annotate(
    "text",
    x = 2.2, y = length(ds_pal_plot) + 0.6,
    label = "Color",
    fontface = "bold",
    hjust = 0.5,
    size = 6 / .pt
  ) +
  scale_fill_manual(values = ds_pal_plot) +
  scale_x_continuous(limits = c(1, 2.4), expand = c(0, 0)) +
  scale_y_continuous(
    limits = c(0.6, length(ds_pal_plot) + 0.8),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.margin = margin(0.5, 0.5, 0.5, 0.5)
  )

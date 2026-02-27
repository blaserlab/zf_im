# histogram of cell areas of our two trained datasets #### ---------------------
own_db_cell_areas_hist <- own_dbs_cell_simplemetrics_df |>
  group_by(img_type) |>
  mutate(n_cells_type = n()) |>
  ungroup() |>
  filter(img_type != "uw") |>
  ggplot(aes(x = area, fill = img_type)) +
  geom_histogram(
    binwidth = 1,
    boundary = 0,
    color = "black",
    linewidth = 0.2,
    alpha = 0.7
  ) +
  facet_grid(img_type ~ ., scales = "free_y", labeller = as_labeller(short_dataset_map)) +
  scale_fill_manual(values = color_map, guide = "none") +
  labs(x = "Cell area (px²)", y = "Count") +
  theme_cowplot() +
  scale_x_continuous(
    breaks = seq(0, max(own_dbs_cell_simplemetrics_df$area, na.rm = TRUE), by = 10),
    minor_breaks = seq(0, max(own_dbs_cell_simplemetrics_df$area, na.rm = TRUE), by = 5)
  )

# vertical violin plots of GT labels cell counts own datasets #### -------------
own_db_cell_count_violin <- own_dbs_image_simplemetrics_df |>
  filter(seg_and_json == TRUE & img_type != "uw") |>
  group_by(img_type) |>
  mutate(n_sets_type = n()) |>
  ungroup() |>
  ggplot(aes(x = img_type, y = n_cells)) +
  geom_violin(
    aes(color = img_type),
    trim = FALSE, fill = NA, alpha = 1, linewidth = 0.3
  ) +
  geom_boxplot(
    width = 0.18, outlier.shape = NA, alpha = 0.35, linewidth = 0.3
  ) +
  geom_point(
    aes(color = img_type),
    position = position_jitter(width = 0.2, height = 0),
    alpha = 0.3, size = 1.2
  ) +
  scale_color_manual(values = color_map, guide = "none") +
  labs(x = "Image Set", y = "Cell count (per image)") +
  scale_y_continuous(breaks = seq(0, max(own_dbs_image_simplemetrics_df$n_cells,  na.rm = TRUE), by = 50),
                     minor_breaks = seq(0, max(own_dbs_image_simplemetrics_df$n_cells,  na.rm = TRUE), by = 25)) +

  theme_cowplot() +
  theme(
    panel.grid.major = element_line(linewidth = 0.3, colour = "darkgrey"),
    panel.grid.minor = element_line(linewidth = 0.2, colour = "lightgrey"),
    panel.grid.major.y = element_line(linewidth = 0.3, colour = "darkgrey"),
    panel.grid.minor.y = element_line(linewidth = 0.2, colour = "lightgrey")
  ) +
  scale_x_discrete(labels = short_dataset_map)

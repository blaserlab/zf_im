## works
label_df <- own_dbs_image_simplemetrics_df |>
  filter(seg_and_json == TRUE, img_type != "uw") |>
  count(img_type, name = "n_sets_type") |>
  mutate(
    x_lab = paste0(short_dataset_map[img_type], "\n(n=", n_sets_type, ")")
  )

x_labs <- setNames(label_df$x_lab, label_df$img_type)
# vertical violin plots of GT labels cell counts own datasets #### -------------
own_db_cell_count_violin <- own_dbs_image_simplemetrics_df |>
  filter(seg_and_json == TRUE & img_type != "uw") |>
  mutate(img_type = factor(img_type, levels =c("keyence", "chem_screen"))) |>
  group_by(img_type) |>
  mutate(n_sets_type = n()) |>
  ungroup() |>
  ggplot(aes(x = img_type, y = n_cells)) +
  geom_violin(
    aes(color = img_type),
    trim = FALSE, fill = NA, alpha = 1, linewidth = 0.5
  ) +
  geom_boxplot(
    width = 0.18, outlier.shape = NA, linewidth = 0.5
  ) +
  geom_point(
    aes(color = img_type),
    position = position_jitter(width = 0.2, height = 0),
    alpha = 0.3, size = 1.2
  ) +
  scale_color_manual(values = method_color_map, guide = "none") +
  labs(x = NULL,  y = "Cell count\n(per image)") +
  scale_y_continuous(breaks = seq(0, max(own_dbs_image_simplemetrics_df$n_cells,  na.rm = TRUE), by = 50),
                     minor_breaks = seq(0, max(own_dbs_image_simplemetrics_df$n_cells,  na.rm = TRUE), by = 25)) +
  theme(
    panel.grid.major = element_line(linewidth = 0.3, colour = "darkgrey"),
    panel.grid.minor = element_line(linewidth = 0.2, colour = "lightgrey"),
    panel.grid.major.y = element_line(linewidth = 0.3, colour = "darkgrey"),
    panel.grid.minor.y = element_line(linewidth = 0.2, colour = "lightgrey"),
    axis.text.x = element_text(size = 7, angle = -45, hjust = 0, vjust = 1),
  ) +
  scale_x_discrete(labels = x_labs)

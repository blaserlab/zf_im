## works
gen_ds_bg_fg_df <- gen_comp_gt_imagewise_df |>
  separate(
    dataset_id,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) |>
  left_join(gen_ds_membership, by = "dataset") |>
  mutate(
    dataset = factor(dataset, levels = rownames_gen_ds_heatmap)
  )

gen_ds_bg_fg <- ggplot(gen_ds_bg_fg_df, aes(x = dataset, y = fg_frac, fill = membership_code)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.5, color = "black") +
  scale_fill_manual(values = gen_ds_pal) +
  theme(plot.margin = margin(r = margin_spacer_right(gen_ds_bg_fg_df$dataset))) +
  gen_ds_patch_theme +
  labs(y = "Cell pixel\nproportion", x = NULL)

gen_ds_bg_fg_zoom <- gen_ds_bg_fg +
  coord_cartesian(ylim = c(0, 0.005))

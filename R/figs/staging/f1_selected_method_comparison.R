source(file.path(getwd(), "R/figs/staging/f1_across_variants.R"))

selected_method_name_map <- c(
  cellpose_sam = "CP",
  stardist = "SD",
  micro_sam = "MS"
)

selected_methods <- c("cellpose_sam", "stardist", "micro_sam")

selected_variant_levels <- unique(c(
  "no_scale",
  as.character(variants)
))

selected_scaled_variant_levels <- setdiff(selected_variant_levels, "no_scale")

selected_variant_labels <- setNames(
  selected_variant_levels,
  selected_variant_levels
)

selected_variant_labels["no_scale"] <- "Full image\nno rescaling"

selected_variant_labels[
  intersect(names(variant_label_map), selected_variant_levels)
] <- unname(
  variant_label_map[
    intersect(names(variant_label_map), selected_variant_levels)
  ]
)

if (!"no_scale" %in% names(variant_color_map)) {
  variant_color_map <- c(
    variant_color_map,
    no_scale = "grey70"
  )
}

selected_variant_color_map <- variant_color_map[selected_variant_levels]

selected_method_all_tbl <- bind_rows(
  gen_comp_pw_full_img_met_df |>
    filter(
      method %in% selected_methods,
      variant %in% selected_scaled_variant_levels
    ) |>
    mutate(
      plot_variant = as.character(variant)
    ),

  full_img_ns_met_df |>
    filter(
      method %in% selected_methods
    ) |>
    mutate(
      variant = "no_scale",
      plot_variant = "no_scale"
    )
) |>
  select(file, method, dataset, plot_variant, f1) |>
  mutate(
    method = as.character(method),
    dataset = as.character(dataset),
    plot_variant = as.character(plot_variant)
  )

selected_method_winners_tbl <- selected_method_all_tbl |>
  group_by(dataset, plot_variant, method) |>
  summarise(
    median_f1 = median(f1, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    method_rank = match(method, selected_methods)
  ) |>
  arrange(
    dataset,
    plot_variant,
    desc(median_f1),
    method_rank
  ) |>
  group_by(dataset, plot_variant) |>
  slice(1) |>
  ungroup() |>
  select(dataset, plot_variant, method)

selected_method_comparison_tbl <- selected_method_all_tbl |>
  semi_join(
    selected_method_winners_tbl,
    by = c("dataset", "plot_variant", "method")
  ) |>
  mutate(
    method = factor(method, levels = selected_methods),
    dataset = factor(
      dataset,
      levels = intersect(dataset_order, unique(dataset))
    ),
    plot_variant = factor(
      plot_variant,
      levels = selected_variant_levels
    ),
    comparison = recode(
      as.character(plot_variant),
      !!!selected_variant_labels
    ),
    comparison = factor(
      comparison,
      levels = rev(unname(selected_variant_labels))
    )
  )

selected_method_labels_tbl <- selected_method_comparison_tbl |>
  group_by(dataset, comparison, method, plot_variant) |>
  summarise(
    label_x = median(f1, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    label = recode(
      as.character(method),
      !!!selected_method_name_map,
      .default = as.character(method)
    ),
    label_x = pmin(label_x + 0.30, 0.97)
  )

selected_method_point_jitter <- position_jitter(
  width = 0,
  height = 0.055,
  seed = 1
)

f1_selected_method_comparison <- selected_method_comparison_tbl |>
  ggplot(
    aes(
      x = f1,
      y = comparison,
      fill = plot_variant,
      colour = plot_variant,
      group = interaction(dataset, comparison, plot_variant, method)
    )
  ) +
  geom_boxplot(
    width = 0.42,
    outlier.shape = NA,
    linewidth = 0.35,
    fill = NA,
    colour = "black"
  ) +
  geom_point(
    shape = 21,
    colour = "black",
    stroke = 0.25,
    alpha = 0.38,
    size = 1.8,
    position = selected_method_point_jitter
  ) +
  geom_text(
    data = selected_method_labels_tbl,
    aes(
      x = label_x,
      y = comparison,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = 0,
    size = 2.5
  ) +
  facet_grid(
    . ~ dataset,
    labeller = labeller(
      dataset = as_labeller(short_dataset_map)
    )
  ) +
  scale_x_continuous(
    limits = c(0, 1.03),
    breaks = seq(0, 1, by = 0.25),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_discrete(drop = FALSE) +
  scale_fill_manual(
    values = selected_variant_color_map,
    breaks = selected_variant_levels,
    labels = unname(selected_variant_labels[selected_variant_levels]),
    drop = FALSE
  ) +
  scale_colour_manual(
    values = selected_variant_color_map,
    breaks = selected_variant_levels,
    labels = unname(selected_variant_labels[selected_variant_levels]),
    drop = FALSE
  ) +
  labs(
    x = "F1 @ IoU ≥ 0.5",
    y = NULL,
    fill = NULL,
    colour = NULL
  ) +
  guides(
    colour = "none",
    fill = "none"
  ) +
  theme(
    legend.position = "none"
  ) +
  cowplot::panel_border(color = "grey60", size = 0.8)

f1_selected_method_comparison

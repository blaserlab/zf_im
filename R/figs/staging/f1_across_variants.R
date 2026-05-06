metrics_tbl <- as_tibble(gen_comp_pw_full_img_met_df)

method_label_cols <- setNames(
  paste0(
    "<span style='color:", method_color_map[names(method_label_map)], ";'>",
    method_label_map,
    "</span>"
  ),
  names(method_label_map)
)

variant_metrics_tbl <- gen_comp_pw_full_img_met_df |>
  filter(variant %in% variants, method != "interhuman") |>
  mutate(plot_variant = variant)

interhuman_metrics_tbl <- gen_comp_pw_full_img_met_df |>
  filter(method == "interhuman") |>
  mutate(
    plot_variant = "interhuman",
    method = "interhuman"
  )

own_method_metrics_tbl <- best_current_own_runs |>
  mutate(
    plot_variant = "own_method",
    method = "own_method"
  )

plot_metrics_tbl <- bind_rows(
  interhuman_metrics_tbl,
  own_method_metrics_tbl,
  variant_metrics_tbl
) |>
  select(file, method, dataset, plot_variant, f1) |>
  mutate(
    method = factor(
      method,
      levels = c(
        "interhuman",
        "own_method",
        setdiff(intersect(method_order, unique(method)), c("interhuman", "own_method"))
      )
    ),
    dataset = factor(dataset, levels = intersect(dataset_order, unique(dataset))),
    plot_variant = factor(plot_variant, levels = c("interhuman", "own_method", variants))
  )


box_dodge <- position_dodge(width = 0.75)

point_dodge <- position_jitterdodge(
  jitter.width = 0.2,
  dodge.width = 0.75
)

f1_across_variants <- bind_rows(
  plot_metrics_tbl,
  plot_metrics_tbl |>
    filter(
      method == "interhuman",
      dataset %in% c("keyence", "chem_screen")
    ) |>
    mutate(dataset = "combined")
) |>
  mutate(
    method = factor(method, levels = method_order),
    dataset = factor(dataset, levels = dataset_order)
  ) |>
  ggplot(
    aes(
      x = method,
      y = f1,
      fill = plot_variant,
      colour = plot_variant,
      group = interaction(method, plot_variant)
    )
  ) +
  geom_violin(
    position = box_dodge,
    width = 0.9,
    fill = NA,
    linewidth = 0.4,
    trim = TRUE
  ) +
  geom_boxplot(
    position = box_dodge,
    width = 0.4,
    outlier.shape = NA,
    linewidth = 0.3,
    fill = NA,
    colour = "black"
  ) +
  geom_point(
    shape = 21,
    colour = "black",
    stroke = 0.3,
    alpha = 0.4,
    size = 2,
    position = point_dodge
  ) +
  facet_grid(
    . ~ dataset,
    scales = "free_x",
    space = "free_x",
    labeller = labeller(
      dataset = as_labeller(short_dataset_map)
    )
  ) +
  scale_x_discrete(labels = method_label_cols, drop = TRUE) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_fill_manual(
    values = variant_color_map,
    breaks = c("interhuman", variants),
    labels = c("Interhuman", unname(variant_label_map[variants])),
    drop = FALSE
  ) +
  scale_colour_manual(
    values = variant_color_map,
    breaks = c("interhuman", variants),
    labels = c("Interhuman", unname(variant_label_map[variants])),
    drop = FALSE
  ) +
  labs(
    x = NULL,
    y = "Per-Img F1 IoU 0.5",
    fill = NULL,
    colour = NULL
  ) +
  guides(
    colour = "none",
    fill = guide_legend(override.aes = list(alpha = 1))
  ) +
  theme(
    legend.position = "top",
    axis.text.x = ggtext::element_markdown(angle = -30, hjust = 0, vjust = 1),
    plot.margin = margin(t = 0, r = 25, b = 0, l = 5.5)
  ) +
  cowplot::panel_border(color = "grey60", size = 0.8)

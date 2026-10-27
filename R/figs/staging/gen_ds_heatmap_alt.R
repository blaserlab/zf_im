##used ggplot instead

embed_map <- embed_raw |>
  separate(
    key,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) %>%
  mutate(across(c(dataset, subdataset), ~na_if(.x, ""))) |>
  left_join(gen_ds_membership |> select(dataset, membership_code), by = "dataset") |>
  select(dataset, path)

embed_cos_max_rn <- embed_cos_max |>
  column_to_rownames("path")

embed_cos_max_mat <- as.matrix(embed_cos_max_rn)

cos_long <- as.data.frame(as.table(embed_cos_max_mat)) |>
  as_tibble() |>
  rename(path_row = Var1, path_col = Var2, value = Freq)

long_grouped <- cos_long %>%
  left_join(embed_map, by = c("path_row" = "path")) %>%
  rename(dataset_row = dataset) %>%
  left_join(embed_map, by = c("path_col" = "path")) %>%
  rename(dataset_col = dataset)

dataset_means <- long_grouped %>%
  group_by(dataset_row, dataset_col) %>%
  summarise(dataset_mean = mean(value, na.rm = TRUE), .groups = "drop")

unique(dataset_means$dataset_row)
dataset_mat <- dataset_means %>%
  pivot_wider(names_from = dataset_col, values_from = dataset_mean) %>%
  column_to_rownames("dataset_row") %>%
  as.matrix()

## adding in membership annotations
membership_vec <- gen_ds_membership$membership_code[
  match(rownames(dataset_mat), gen_ds_membership$dataset)
]

names(membership_vec) <- rownames(dataset_mat)

membership_levels_wanted <- c(
  "keyence",
  "chem_screen",
  "micro+cellpose+stardist",
  "micro+cellpose",
  "micro+stardist",
  "cellpose+stardist",
  "micro_sam",
  "cellpose_sam",
  "stardist",
  "none"
)

membership_vec <- factor(membership_vec, levels = membership_levels_wanted)
ord <- order(membership_vec, rownames(dataset_mat))

dataset_mat <- dataset_mat[ord, ord, drop = FALSE]
hc <- hclust(as.dist(1 - dataset_mat), method = "average")

## the combined figure uses ggplots so the flipped boxplots and heatmap all share
## the same discrete dataset y scale. Rows and columns both follow the clustering
## dendrogram order while the left row dendrogram remains hidden.

relabel_chem_screen <- function(x) {
  gsub("chem_screen", "opera_phenix", x, fixed = TRUE)
}

gen_ds_row_levels <- rownames(dataset_mat)[hc$order]
gen_ds_col_levels <- colnames(dataset_mat)[hc$order]
gen_ds_y_limits <- rev(gen_ds_row_levels)
gen_ds_y_scale_labeled <- scale_y_discrete(
  limits = gen_ds_y_limits,
  labels = relabel_chem_screen,
  drop = FALSE,
  name = NULL
)
gen_ds_y_scale_unlabeled <- scale_y_discrete(
  limits = gen_ds_y_limits,
  breaks = NULL,
  drop = FALSE,
  name = NULL
)

gen_ds_bg_fg_integrated_df <- gen_comp_gt_imagewise_df |>
  separate(
    dataset_id,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) |>
  left_join(gen_ds_membership, by = "dataset") |>
  mutate(
    dataset = factor(dataset, levels = gen_ds_row_levels),
    value = fg_frac
  ) |>
  filter(!is.na(dataset), !is.na(value), is.finite(value))

gen_ds_cellwise_integrated_df <- gen_comp_gt_cellwise_df |>
  mutate(roi_vs_bg_z = (roi_med - outer_med) / outer_mad) |>
  separate(
    dataset_id,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) |>
  left_join(gen_ds_membership, by = "dataset") |>
  mutate(dataset = factor(dataset, levels = gen_ds_row_levels)) |>
  pivot_longer(
    cols = all_of(c("area_px", "roi_vs_bg_z")),
    names_to = "metric",
    values_to = "value"
  ) |>
  filter(!is.na(dataset), !is.na(value), is.finite(value)) |>
  group_by(metric) |>
  filter(
    value >= quantile(value, 0.01),
    value <= quantile(value, 0.99)
  ) |>
  ungroup()

gen_ds_patch_theme <- theme(
  axis.text.y = element_blank(),
  axis.ticks.y = element_blank(),
  axis.title = element_blank(),
  legend.position = "none",
  panel.grid.major.y = element_blank(),
  panel.grid.minor = element_blank(),
  axis.text.x = element_text(size = 6, angle = -30, hjust = 0, vjust = 1),
  plot.title = element_text(size = 8, face = "bold", hjust = 0.5, margin = margin(b = 1)),
  plot.title.position = "plot",
  plot.margin = margin(0.5, 1.5, 1.5, 1.5)
)

make_gen_ds_flipped_boxplot <- function(plot_df, x_lab) {
  ggplot(plot_df, aes(x = value, y = dataset, fill = membership_code)) +
    geom_boxplot(outlier.shape = NA, alpha = 0.5, color = "black") +
    scale_fill_manual(values = gen_ds_pal) +
    gen_ds_y_scale_unlabeled +
    gen_ds_patch_theme +
    theme(
      axis.text.x = element_text(
        size = 8,
        angle = -30,
        hjust = 0,
        vjust = 1
      ),
      axis.title.x = element_blank()
    ) +
    labs(title = x_lab, x = NULL, y = NULL)
}

gen_ds_bg_fg_flipped <- make_gen_ds_flipped_boxplot(
  gen_ds_bg_fg_integrated_df,
  "Cell pixel\nproportion"
)

gen_ds_area_px_flipped <- make_gen_ds_flipped_boxplot(
  gen_ds_cellwise_integrated_df |> filter(metric == "area_px"),
  "Area (Px)"
)

gen_ds_roi_vs_bg_z_flipped <- make_gen_ds_flipped_boxplot(
  gen_ds_cellwise_integrated_df |> filter(metric == "roi_vs_bg_z"),
  "Cell vs. background\nintensity z-score"
)

gen_ds_heatmap_tile_df <- as.data.frame(as.table(dataset_mat)) |>
  as_tibble() |>
  rename(dataset_row = Var1, dataset_col = Var2, value = Freq) |>
  mutate(
    dataset_row = factor(dataset_row, levels = gen_ds_row_levels),
    dataset_col = factor(dataset_col, levels = gen_ds_col_levels)
  )

gen_ds_heatmap_tile_plot <- ggplot(
  gen_ds_heatmap_tile_df,
  aes(x = dataset_col, y = dataset_row, fill = value)
) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_x_discrete(
    limits = gen_ds_col_levels,
    labels = relabel_chem_screen,
    drop = FALSE,
    expand = c(0, 0)
  ) +
  scale_fill_gradientn(
    colors = c("grey95", "#7F0000"),
    limits = range(dataset_mat, na.rm = TRUE),
    guide = "none"
  ) +
  gen_ds_y_scale_labeled +
  labs(x = NULL, y = "Dataset") +
  theme(
    axis.text.x = element_text(size = 8, angle = -30, hjust = 0, vjust = 1),
    axis.text.y = element_text(size = 8),
    axis.title = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  )
gen_ds_hclust_segments <- function(hclust_obj) {
  n_leaves <- length(hclust_obj$order)
  node_x <- numeric(2 * n_leaves - 1)
  node_y <- numeric(2 * n_leaves - 1)

  node_x[seq_len(n_leaves)] <- match(seq_len(n_leaves), hclust_obj$order)

  purrr::map_dfr(seq_len(nrow(hclust_obj$merge)), function(i) {
    children <- hclust_obj$merge[i, ]
    child_nodes <- if_else(children < 0, -children, n_leaves + children)
    parent_node <- n_leaves + i
    parent_height <- hclust_obj$height[i]

    node_x[parent_node] <<- mean(node_x[child_nodes])
    node_y[parent_node] <<- parent_height

    tibble(
      x = c(node_x[child_nodes[1]], node_x[child_nodes[2]], node_x[child_nodes[1]]),
      y = c(node_y[child_nodes[1]], node_y[child_nodes[2]], parent_height),
      xend = c(node_x[child_nodes[1]], node_x[child_nodes[2]], node_x[child_nodes[2]]),
      yend = c(parent_height, parent_height, parent_height)
    )
  })
}

gen_ds_column_dend_segments <- gen_ds_hclust_segments(hc)

gen_ds_column_dend_plot <- ggplot(gen_ds_column_dend_segments) +
  geom_segment(
    aes(x = x, y = y, xend = xend, yend = yend),
    linewidth = 0.25,
    colour = "black"
  ) +
  scale_x_continuous(
    limits = c(0.5, length(gen_ds_col_levels) + 0.5),
    breaks = NULL,
    labels = NULL,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(
      0,
      max(gen_ds_column_dend_segments$yend, na.rm = TRUE)
    ),
    breaks = NULL,
    labels = NULL,
    expand = expansion(
      mult = c(0, 0.01)
    )
  ) +
  labs(x = NULL, y = NULL) +
  theme_void() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  )

gen_ds_column_membership_df <- tibble(
  dataset = factor(gen_ds_col_levels, levels = gen_ds_col_levels),
  membership_code = gen_ds_membership$membership_code[
    match(gen_ds_col_levels, gen_ds_membership$dataset)
  ]
)

gen_ds_column_membership_plot <- ggplot(
  gen_ds_column_membership_df,
  aes(x = dataset, y = 1, fill = membership_code)
) +
  geom_tile(color = NA) +
  scale_fill_manual(
    values = gen_ds_pal,
    guide = "none"
  ) +
  scale_x_discrete(
    limits = gen_ds_col_levels,
    breaks = NULL,
    labels = NULL,
    drop = FALSE,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0.5, 1.5),
    breaks = NULL,
    labels = NULL,
    expand = c(0, 0)
  ) +
  labs(x = NULL, y = NULL, fill = NULL) +
  guides(fill = "none") +
  theme_void() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  )

gen_ds_heatmap_metrics_widths <- c(2.5, 1.2, 1.2, 1.4)

gen_ds_column_dend_row_gg <- (
  gen_ds_column_dend_plot |
    patchwork::plot_spacer() |
    patchwork::plot_spacer() |
    patchwork::plot_spacer()
) +
  patchwork::plot_layout(widths = gen_ds_heatmap_metrics_widths)

gen_ds_column_membership_row_gg <- (
  gen_ds_column_membership_plot |
    patchwork::plot_spacer() |
    patchwork::plot_spacer() |
    patchwork::plot_spacer()
) +
  patchwork::plot_layout(widths = gen_ds_heatmap_metrics_widths)

gen_ds_heatmap_gg <-
  gen_ds_column_dend_plot /
  gen_ds_column_membership_plot /
  gen_ds_heatmap_tile_plot +
  patchwork::plot_layout(
    heights = c(0.45, 0.20, 6)
  )

gen_ds_heatmap_body_gg <- (
  gen_ds_heatmap_gg |
    gen_ds_bg_fg_flipped |
    gen_ds_area_px_flipped |
    gen_ds_roi_vs_bg_z_flipped
) +
  patchwork::plot_layout(widths = gen_ds_heatmap_metrics_widths)

### FOR LABELLING

membership_label_map <- c(
  keyence = "Keyence",
  chem_screen = "Opera Phenix",
  `micro+cellpose+stardist` = "MS + CP + SD",
  `micro+cellpose` = "MS + CP",
  `micro+stardist` = "MS + SD",
  `cellpose+stardist` = "CP + SD",
  micro_sam = "Micro-SAM",
  cellpose_sam = "Cellpose-SAM",
  stardist = "StarDist",
  none = "None"
)

membership_levels_present <- membership_levels_wanted[
  membership_levels_wanted %in% names(gen_ds_pal)
]
heatmap_legend_df <- tibble::tibble(
  x = 1,
  y = seq(
    min(dataset_mat, na.rm = TRUE),
    max(dataset_mat, na.rm = TRUE),
    length.out = 100
  ),
  value = y
)

heatmap_scale_legend_plot <- ggplot(
  heatmap_legend_df,
  aes(x = x, y = y, fill = value)
) +
  geom_tile() +
  scale_fill_gradientn(
    colors = c("grey95", "#7F0000"),
    limits = range(dataset_mat, na.rm = TRUE),
    name = "Average pairwise\ncosine similarity",
    guide = guide_colorbar(
      direction = "vertical",
      title.position = "top",
      title.hjust = 0,
      barheight = grid::unit(1.6, "cm"),
      barwidth = grid::unit(0.28, "cm"),
      ticks = TRUE
    )
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.margin = margin(0, 0, 0, 0)
  )
heatmap_scale_legend <- cowplot::get_legend(heatmap_scale_legend_plot)

membership_legend_df <- tibble::tibble(
  x = 1,
  y = seq_along(membership_levels_present),
  membership_code = factor(
    membership_levels_present,
    levels = membership_levels_present
  )
)
membership_legend_plot <- ggplot(
  membership_legend_df,
  aes(x = x, y = y, fill = membership_code)
) +
  geom_tile() +
  scale_fill_manual(
    values = gen_ds_pal,
    breaks = membership_levels_present,
    labels = unname(membership_label_map[membership_levels_present]),
    name = "Model trained on",
    guide = guide_legend(
      direction = "vertical",
      title.position = "top",
      title.hjust = 0,
      ncol = 1,
      byrow = TRUE,
      override.aes = list(alpha = 1)
    )
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.key.size = grid::unit(0.28, "cm"),
    legend.margin = margin(0, 0, 0, 0)
  )
membership_legend <- cowplot::get_legend(membership_legend_plot)

rel_heights = c(1, 2)

gen_ds_vertical_legend <- cowplot::plot_grid(
  membership_legend,
  heatmap_scale_legend,
  ncol = 1,
  align = "v",
  axis = "lr",
  rel_heights = c(1, 2)
)

rm(
  embed_map, embed_cos_max_rn, embed_cos_max_mat, cos_long, long_grouped,
  dataset_means, dataset_mat, membership_vec, membership_levels_wanted, ord, hc,
  relabel_chem_screen, gen_ds_row_levels, gen_ds_col_levels, gen_ds_y_limits,
  gen_ds_y_scale_labeled, gen_ds_y_scale_unlabeled, gen_ds_bg_fg_integrated_df,
  gen_ds_cellwise_integrated_df, gen_ds_patch_theme, make_gen_ds_flipped_boxplot,
  gen_ds_bg_fg_flipped, gen_ds_area_px_flipped, gen_ds_roi_vs_bg_z_flipped,
  gen_ds_heatmap_tile_df, gen_ds_heatmap_tile_plot, gen_ds_hclust_segments,
  gen_ds_column_dend_segments, gen_ds_column_dend_plot, gen_ds_column_membership_df,
  gen_ds_column_membership_plot, gen_ds_heatmap_metrics_widths,
  gen_ds_column_dend_row_gg, gen_ds_column_membership_row_gg, gen_ds_heatmap_gg,
  membership_label_map, membership_levels_present, heatmap_legend_df,
  heatmap_scale_legend_plot, heatmap_scale_legend, membership_legend_df,
  membership_legend_plot, membership_legend, rel_heights, gen_ds_vertical_legend
)

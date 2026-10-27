#TODO:  figure out what happened to neurips

## Rewrite of gen_ds_heatmap_alt.R using the SummarizedHeatmap package.
##
## The panels in the original version (heatmap + dendrogram + membership
## strip + three flipped boxplots) were stitched together with patchwork's
## `|`/`/` operators and manually duplicated discrete y scales, which didn't
## reliably align the heatmap's row grid with the boxplots' row grid (the
## heatmap column is itself a 3-row stack -- dendrogram, membership strip,
## tile grid -- so the boxplots' single panel didn't line up against the
## nested stack's bottom panel). Here, every panel sits in one shared
## patchwork grid design with explicit blank cells standing in for the
## dendrogram/annotation rows above the boxplot columns, so the data rows
## are a single aligned grid row across all panels.

## 1. dataset x dataset mean pairwise cosine similarity ----------------------

embed_map <- embed_raw |>
  # separate_wider_delim() is a large speedup over separate() at this scale
  # (both do the same split; separate() just builds it on a slower regex path)
  separate_wider_delim(
    key,
    delim    = ":",
    names    = c("dataset", "subdataset"),
    too_few  = "align_start",
    too_many = "merge"
  ) |>
  mutate(across(c(dataset, subdataset), ~ na_if(.x, ""))) |>
  select(dataset, path)

embed_sim_mat <- embed_cos_max |>
  column_to_rownames("path") |>
  as.matrix()

# aggregate dataset x dataset mean similarity directly from the matrix,
# rather than reshaping it to a long (23M-row, one per path-pair) table and
# joining/summarising that -- same result, ~300x faster. rowsum() sums rows
# within each dataset group; doing that once on the matrix and once on its
# transpose sums both dimensions into per-dataset-pair blocks, and dividing
# each axis by its group size turns those block sums into block means.
embed_dataset <- embed_map$dataset[match(rownames(embed_sim_mat), embed_map$path)]
dataset_n <- table(embed_dataset)
dataset_block_sums <- rowsum(t(rowsum(embed_sim_mat, embed_dataset)), embed_dataset)
dataset_sim_mat <- dataset_block_sums |>
  sweep(1, dataset_n[rownames(dataset_block_sums)], "/") |>
  sweep(2, dataset_n[colnames(dataset_block_sums)], "/") |>
  t()

# the chem_screen dataset is displayed under its current name everywhere
# downstream (heatmap axes, QC boxplot axis); membership codes are untouched
recode_display <- function(x) recode(x, chem_screen = "opera_phenix")

dimnames(dataset_sim_mat) <- list(
  recode_display(rownames(dataset_sim_mat)),
  recode_display(colnames(dataset_sim_mat))
)

# average-linkage clustering on 1 - cosine similarity. This distance isn't
# one of stats::dist()'s built-in methods, so SummarizedHeatmap()'s default
# clustering (euclidean distance between similarity profiles) wouldn't
# reproduce it; compute it by hand and inject it below instead.
dataset_hc <- hclust(as.dist(1 - dataset_sim_mat), method = "average")

## 2. dataset annotation: which segmentation models were trained on it ------

gen_ds_membership_levels <- c(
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

gen_ds_membership_labels <- c(
  keyence                   = "Keyence",
  chem_screen               = "Opera Phenix",
  `micro+cellpose+stardist` = "MS + CP + SD",
  `micro+cellpose`          = "MS + CP",
  `micro+stardist`          = "MS + SD",
  `cellpose+stardist`       = "CP + SD",
  micro_sam                 = "Micro-SAM",
  cellpose_sam               = "Cellpose-SAM",
  stardist                  = "StarDist",
  none                      = "None"
)

gen_ds_membership_levels_present <- gen_ds_membership_levels[
  gen_ds_membership_levels %in% names(gen_ds_pal)
]

gen_ds_membership_pal <- gen_ds_pal[gen_ds_membership_levels_present] |>
  set_names(gen_ds_membership_labels[gen_ds_membership_levels_present])

dataset_annot <- gen_ds_membership |>
  select(dataset, membership_code) |>
  mutate(
    dataset = recode_display(dataset),
    membership_code = factor(
      gen_ds_membership_labels[membership_code],
      levels = unname(gen_ds_membership_labels[gen_ds_membership_levels])
    )
  ) |>
  column_to_rownames("dataset")
dataset_annot <- dataset_annot[rownames(dataset_sim_mat), , drop = FALSE]

## 3. assemble the SummarizedHeatmap -----------------------------------------

gen_ds_heatmap_sh <- SummarizedHeatmap(
  dataset_sim_mat,
  rowData = dataset_annot,
  colData = dataset_annot,
  clusterRows = FALSE,
  clusterCols = FALSE
) |>
  # inject the hand-computed 1-cosine-similarity clustering (see above);
  # internal setters, since the public constructor only knows how to
  # cluster via stats::dist()'s built-in distance methods
  SummarizedHeatmap:::.setRowClustering(as.dendrogram(dataset_hc), dataset_hc$order) |>
  SummarizedHeatmap:::.setColClustering(as.dendrogram(dataset_hc), dataset_hc$order)
validObject(gen_ds_heatmap_sh)

gen_ds_row_levels <- rownames(gen_ds_heatmap_sh)[rowOrder(gen_ds_heatmap_sh)]

## 4. per-image / per-cell QC metrics, reordered to match the heatmap -------

dataset_annot_tbl <- as_tibble(dataset_annot, rownames = "dataset")

gen_ds_bg_fg_df <- gen_comp_gt_imagewise_df |>
  separate_wider_delim(
    dataset_id,
    delim    = ":",
    names    = c("dataset", "subdataset"),
    too_few  = "align_start",
    too_many = "merge"
  ) |>
  mutate(
    dataset = recode_display(dataset),
    dataset = factor(dataset, levels = gen_ds_row_levels),
    value = fg_frac
  ) |>
  filter(!is.na(dataset), !is.na(value), is.finite(value)) |>
  left_join(dataset_annot_tbl, by = "dataset")

gen_ds_cellwise_df <- gen_comp_gt_cellwise_df |>
  mutate(roi_vs_bg_z = (roi_med - outer_med) / outer_mad) |>
  # separate_wider_delim() is ~30x faster than separate() at this scale
  # (539k rows); both do the same split
  separate_wider_delim(
    dataset_id,
    delim    = ":",
    names    = c("dataset", "subdataset"),
    too_few  = "align_start",
    too_many = "merge"
  ) |>
  mutate(
    dataset = recode_display(dataset),
    dataset = factor(dataset, levels = gen_ds_row_levels)
  ) |>
  pivot_longer(
    cols = all_of(c("area_px", "roi_vs_bg_z")),
    names_to = "metric",
    values_to = "value"
  ) |>
  filter(!is.na(dataset), !is.na(value), is.finite(value)) |>
  # trim the extreme 1% tails per metric before plotting
  mutate(
    .by = metric,
    keep = value >= quantile(value, 0.01) & value <= quantile(value, 0.99)
  ) |>
  filter(keep) |>
  select(-keep) |>
  left_join(dataset_annot_tbl, by = "dataset")

## 5. plot components ---------------------------------------------------

gen_ds_col_dend_gg <- plotColDendro(gen_ds_heatmap_sh)

gen_ds_col_annot_gg <- plotColData(
  gen_ds_heatmap_sh,
  vars = c("Model trained on" = "membership_code"),
  palette = gen_ds_membership_pal
) +
  scale_y_discrete(position = "left", expand = expansion(add = 0)) +
  theme(
    axis.text = element_text(size = axis_text_fontsize),
    # hjust = 1 anchors text at its right (near) edge, hugging the tiles
    # now that the axis sits on the left instead of the right
    axis.text.y = element_text(size = axis_text_fontsize, hjust = 1)
  )

gen_ds_main_gg <- plotHeatmapMain(
  gen_ds_heatmap_sh,
  # low == mid with midpoint pinned to the data minimum reproduces a plain
  # two-colour sequential gradient using plotHeatmapMain()'s diverging scale
  low = "grey95", mid = "grey95", high = "#7F0000",
  midpoint = min(dataset_sim_mat),
  fillTitle = "Average pairwise\ncosine similarity"
) +
  # plotHeatmapMain() puts row labels on the right by default; move them to
  # the left since this panel is the leftmost one in the composed figure
  scale_y_discrete(position = "left", expand = expansion(add = 0)) +
  theme(
    axis.text = element_text(size = axis_text_fontsize),
    # hjust = 1 anchors text at its right (near) edge, hugging the tiles
    # now that the axis sits on the left instead of the right
    axis.text.y = element_text(size = axis_text_fontsize, hjust = 1)
  ) +
  theme_x30

# QC metric labels, in display order, for the facet strips above each panel
gen_ds_qc_metric_labels <- c(
  fg_frac     = "Cell pixel\nproportion",
  area_px     = "Area (Px)",
  roi_vs_bg_z = "Cell vs. background\nintensity z-score"
)

gen_ds_qc_df <- bind_rows(
  gen_ds_bg_fg_df |> mutate(metric = "fg_frac"),
  gen_ds_cellwise_df
) |>
  select(dataset, membership_code, metric, value) |>
  mutate(
    metric = factor(
      gen_ds_qc_metric_labels[metric],
      levels = unname(gen_ds_qc_metric_labels)
    )
  )

# a single faceted plot keeps each metric's strip title directly above its
# own panel -- stitching three separate ggplots together with patchwork left
# their titles floating free of the panels they belonged to
gen_ds_qc_gg <- ggplot(gen_ds_qc_df, aes(x = value, y = dataset, fill = membership_code)) +
  geom_boxplot(
    outlier.shape = NA, alpha = 0.5, color = "black",
    show.legend = FALSE
  ) +
  scale_y_discrete(limits = gen_ds_row_levels, drop = FALSE) +
  scale_fill_manual(values = gen_ds_membership_pal) +
  facet_wrap(~metric, nrow = 1, scales = "free_x") +
  labs(x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = axis_text_fontsize, face = "bold"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(size = axis_text_fontsize, angle = -30, hjust = 0, vjust = 1),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(2, 2, 2, 2)
  )

## 6. compose -----------------------------------------------------------

gen_ds_heatmap_body_gg <- patchwork::wrap_plots(
  A = gen_ds_col_dend_gg,
  B = gen_ds_col_annot_gg,
  C = gen_ds_main_gg,
  D = free(gen_ds_qc_gg, type = "space"),
  G = patchwork::guide_area(),
  design = "
A#G
B#G
CDG
",
  heights = c(0.45, 0.2, 6),
  widths = c(2.6, 3.5, 2.4),
  guides = "collect"
)
gen_ds_heatmap_body_gg

# rm(
#   embed_map, embed_sim_mat, embed_dataset, dataset_n, dataset_block_sums,
#   dataset_sim_mat, recode_display, dataset_hc,
#   gen_ds_membership_levels, gen_ds_membership_labels,
#   gen_ds_membership_levels_present, gen_ds_membership_pal, dataset_annot,
#   dataset_annot_tbl, gen_ds_heatmap_sh, gen_ds_row_levels, gen_ds_bg_fg_df,
#   gen_ds_cellwise_df, gen_ds_col_dend_gg, gen_ds_col_annot_gg, gen_ds_main_gg,
#   gen_ds_qc_metric_labels, gen_ds_qc_df, gen_ds_qc_gg
# )

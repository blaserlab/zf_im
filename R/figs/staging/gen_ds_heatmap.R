##works but we can make it much cleaner with SummarizedHeatmap.  Complex Hetmap is disgusting.
library(ComplexHeatmap)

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
membership_vec_ord <- membership_vec[ord]

ha_left <- rowAnnotation(
  `Model\ntrained on` = membership_vec_ord,
  col = list(`Model\ntrained on` = gen_ds_pal),
  show_annotation_name = TRUE,
  annotation_name_gp = grid::gpar(fontsize = 8, fontface="bold"),
  show_legend=FALSE
)

ha_top <- HeatmapAnnotation(
  `Model trained on` = membership_vec_ord,
  col = list(`Model trained on` = gen_ds_pal),
  show_annotation_name = FALSE,
  show_legend=FALSE
  )

col_fun <- circlize::colorRamp2(
  c(
    min(dataset_mat, na.rm = TRUE),
    max(dataset_mat, na.rm = TRUE)
  ),
  c("grey95", "#7F0000")
)

hc <- hclust(as.dist(1 - dataset_mat), method = "average")

## heatmap
gen_ds_heatmap <- Heatmap(
  dataset_mat,
  col = col_fun,
  name = "Mean pairwise\ncosine similarity",
  cluster_rows = hc,
  cluster_columns = hc,
  show_row_dend = TRUE,
  show_column_dend = TRUE,

  rect_gp = grid::gpar(col = "white"),
  top_annotation = ha_top,
  left_annotation = ha_left,
  show_heatmap_legend = FALSE,
  column_title = "Dataset",
  column_title_gp = gpar(fontsize = 10, fontface="bold"),
  row_names_gp = gpar(fontsize = 8),
  column_names_gp = gpar(fontsize = 8),
  column_title_side = "bottom",
)

hc <- hclust(as.dist(1 - dataset_mat), method = "average")

gen_ds_heatmap_large <- Heatmap(
  dataset_mat,
  col = col_fun,
  name = "Mean pairwise\ncosine similarity",

  cluster_rows = hc,
  cluster_columns = hc,
  show_row_dend = TRUE,
  show_column_dend = TRUE,

  rect_gp = grid::gpar(col = "white"),
  top_annotation = ha_top,
  left_annotation = ha_left,
  show_heatmap_legend = FALSE,
  column_title = "Dataset",
  column_title_gp = gpar(fontsize = 10, fontface = "bold"),
  row_names_gp = gpar(fontsize = 10),
  column_names_gp = gpar(fontsize = 10),
  column_title_side = "bottom"
)
lgd <- Legend(
  title = "Mean pairwise\ncosine similarity",
  col_fun = col_fun,
  direction = "horizontal",
  title_gp = grid::gpar(fontsize = 8),
  labels_gp = grid::gpar(fontsize = 6),
  legend_width = unit(25, "mm"),
  grid_height = unit(3, "mm")
)

draw(lgd)
rownames_gen_ds_heatmap <- rownames(dataset_mat)
save(rownames_gen_ds_heatmap, file = "~/xavier_workspace/zf_im/R/stats/intermed_files/rownames_gen_ds_heatmap.Rda")

source(file.path(getwd(), "R/figs/staging/f1_across_variants.R"))

library(dplyr)
library(tidyr)
library(purrr)

plot_metrics_tbl2 <- bind_rows(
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
    dataset = factor(dataset, levels = dataset_order),
    plot_variant = factor(
      plot_variant,
      levels = c("interhuman", "own_method", variants)
    )
  )

best_variant_pts <- plot_metrics_tbl2 |>
  filter(!method %in% c("interhuman", "own_method")) |>
  group_by(dataset, method, plot_variant) |>
  summarise(
    mean_f1 = mean(f1, na.rm = TRUE),
    y_top = max(f1, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(dataset, method) |>
  slice_max(mean_f1, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    method = factor(method, levels = method_order),
    dataset = factor(dataset, levels = dataset_order),
    plot_variant = factor(
      plot_variant,
      levels = c("interhuman", "own_method", variants)
    ),
    variant = as.character(plot_variant)
  )

chosen_gen_models <- gen_comp_pw_full_img_met_df |>
  semi_join(
    best_variant_pts |>
      distinct(dataset, method, variant),
    by = c("dataset", "method", "variant")
  )

shared_cols <- intersect(colnames(chosen_gen_models), colnames(best_current_own_runs))

combined_best_vals <- bind_rows(
  chosen_gen_models |> select(all_of(shared_cols)),
  best_current_own_runs |> select(all_of(shared_cols))
) |>
  mutate(
    root_name = tools::file_path_sans_ext(basename(file))
  )

print(combined_best_vals |> distinct(dataset, method, variant))

img_profiles <- combined_best_vals |>
  group_by(dataset, root_name, method) |>
  summarise(f1 = mean(f1, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(
    names_from = method,
    values_from = f1
  )

score_representative_images <- function(df_dataset) {
  method_cols <- setdiff(names(df_dataset), c("dataset", "root_name"))

  df_complete <- df_dataset |>
    filter(if_all(all_of(method_cols), ~ !is.na(.x)))

  if (nrow(df_complete) == 0) {
    return(tibble())
  }

  global_vec <- df_complete |>
    summarise(across(all_of(method_cols), ~ mean(.x, na.rm = TRUE))) |>
    unlist(use.names = FALSE)

  df_complete |>
    rowwise() |>
    mutate(
      profile_cor = cor(c_across(all_of(method_cols)), global_vec),
      profile_dist = sqrt(sum((c_across(all_of(method_cols)) - global_vec)^2))
    ) |>
    ungroup() |>
    arrange(desc(profile_cor), profile_dist)
}

representative_scores <- img_profiles |>
  group_split(dataset) |>
  map_dfr(score_representative_images)

best_representative_image <- representative_scores |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
    )
  ) |>
  group_by(root_name, dataset_source) |>
  mutate(mean_cor = mean(profile_cor, na.rm = TRUE)) |>
  ungroup() |>
  group_by(dataset_source) |>
  slice_max(mean_cor, n = 50, with_ties = FALSE) |>
  ungroup()

best_representative_method_variants <- combined_best_vals |>
  semi_join(
    best_representative_image |>
      select(dataset, root_name),
    by = c("dataset", "root_name")
  ) |>
  distinct(dataset, root_name, method, variant, .keep_all = TRUE)

to_windows_x_path <- function(path) {
  prefix <- "/home/OSUMC.EDU/vesc06/network/X/"

  path <- as.character(path)
  out <- rep(NA_character_, length(path))

  not_na <- !is.na(path)
  p <- path[not_na]

  p <- path.expand(p)
  p <- gsub("\\\\", "/", p)
  p <- gsub("(?<!:)/{2,}", "/", p, perl = TRUE)

  bad <- !startsWith(p, prefix)
  if (any(bad)) {
    stop(
      "Some paths do not start with expected prefix, e.g.:\n",
      paste(utils::head(p[bad], 3), collapse = "\n")
    )
  }

  rest <- substring(p, nchar(prefix) + 1)
  out[not_na] <- paste0("X:/", rest)
  out
}

own_w_overlap <- best_current_own_runs |>
  mutate(
    root_name = tools::file_path_sans_ext(basename(file)),
    overlap_path = file.path(
      dirname(path.expand(best_json_path)),
      "validation", "stitched", paste0(root_name, "_overlap.png")
    )
  )

select_final <- intersect(colnames(own_w_overlap), colnames(gen_comp_pw_full_img_met_df))

combined_all_vals <- bind_rows(
  own_w_overlap |> select(all_of(select_final)),
  gen_comp_pw_full_img_met_df |> select(all_of(select_final))
) |>
  semi_join(
    best_representative_method_variants,
    by = c("dataset", "root_name", "method", "variant")
  ) |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
    ),
    overlap_path = path.expand(as.character(overlap_path)),
    overlap_root = to_windows_x_path(dirname(overlap_path)),
    bbox_path = file.path(overlap_root, paste0(root_name, "_overlap_bbox.png")),
    overlap_path = file.path(overlap_root, paste0(root_name, "_overlap.png"))
  )

val_overlap_paths <- bind_rows(
  own_w_overlap |> select(all_of(select_final)),
  gen_comp_pw_full_img_met_df |> select(all_of(select_final))
) |>
  mutate(final_dir_path = as.character(dirname(overlap_path))) |>
  distinct(final_dir_path) |>
  pull(final_dir_path) |>
  as.list()

writeLines(
  unlist(val_overlap_paths),
  "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/val_overlap_paths.txt"
)

all_best_jsons_own <- unique(as.character(own_hspc_metrics_all$best_json_path))

writeLines(
  all_best_jsons_own,
  "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/all_best_jsons_own.txt"
)

combined_all_vals <- combined_all_vals |>
  mutate(
    bbox_path = chartr("/", "\\", bbox_path),
    overlap_path = chartr("/", "\\", overlap_path)
  )

b5 <- combined_all_vals |>
  filter(root_name ==  "B5_12092025" & dataset == "chem_screen")

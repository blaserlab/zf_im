## works but need to move data to data package, especially if final

library(jsonlite)

dataset_pref_order <- c("Keyence", "Chem Screen", "Oversized\nChem Screen")

plot_cht_results_multi <- function(
    dfs,
    json_paths,
    dataset_names,
    methods = dataset_names,
    metric_cols = c("cell_detected_frac", "single_dice")
) {
  stopifnot(length(dfs) == length(json_paths))
  stopifnot(length(dfs) == length(dataset_names))
  stopifnot(length(dfs) == length(methods))

  all_df <- purrr::map_dfr(seq_along(dfs), function(i) {
    dict <- jsonlite::fromJSON(path.expand(json_paths[i]))
    n_train <- length(dict[["train_imgs"]])

    read_csv(path.expand(dfs[i]), show_col_types = FALSE) |>
      pivot_longer(
        cols = dplyr::all_of(metric_cols),
        names_to = "metric",
        values_to = "value"
      ) |>
      mutate(
        dataset = factor(dataset_names[i], levels = dataset_pref_order),
        method = factor(methods[i], levels = names(method_color_map)),
        n_train = n_train
      )
  }) |>
    mutate(
      dataset_label = paste0(as.character(dataset), "\n(n=", n_train, ")")
    )

  label_levels <- all_df |>
    distinct(dataset, dataset_label) |>
    arrange(dataset) |>
    pull(dataset_label)

  all_df <- all_df |>
    mutate(dataset_label = factor(dataset_label, levels = label_levels))

  mean_df <- all_df |>
    group_by(metric, dataset, dataset_label, method, n_train) |>
    summarise(
      mean_value = mean(value, na.rm = TRUE),
      sd_value = sd(value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      ymin = pmax(mean_value - sd_value, 0),
      ymax = pmin(mean_value + sd_value, 1)
    )

  metric_lab_map <- c(
    cell_detected_frac = "% Cells in\nCHT Pred",
    single_dice = "DICE"
  )

  combined_plot <- ggplot() +
    geom_col(
      data = mean_df,
      aes(x = metric, y = mean_value, fill = method),
      alpha = 0.4,
      color = "black",
      width = 0.65
    ) +
    geom_errorbar(
      data = mean_df,
      aes(x = metric, ymin = ymin, ymax = ymax),
      width = 0.15,
      linewidth = 0.4,
      color = "black"
    ) +
    geom_jitter(
      data = all_df,
      aes(x = metric, y = value, fill = method),
      shape = 21,
      color = "black",
      size = 2,
      width = 0.30,
      alpha = 0.8
    ) +
    facet_wrap(~ dataset_label, nrow = 1) +
    labs(
      x = NULL,
      y = "Validation image\nmetric value"
    ) +
    scale_x_discrete(labels = metric_lab_map) +
    scale_fill_manual(values = method_color_map, labels = method_label_map) +
    scale_colour_manual(values = method_color_map, labels = method_label_map) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = element_blank(),
      strip.text = element_text(face = "plain"),
      axis.title.y.left = element_text(),
      axis.title.y.right = element_blank()
    )

  list(
    data = all_df,
    mean_data = mean_df,
    combined_plot = combined_plot
  )
}
output_dir <- "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output"

dfs <- c(
  file.path(output_dir, "aug_lr_key_loop", "original_rotation__pick_red__lr0.0001",
            "full_img_split", "full_img_split_pick_red_original_rotation_tested_03_13_2026_per_img_dice_met.csv"),
  file.path(output_dir, "aug_lr_cs_loop", "original_rotation__pick_red__lr0.0001",
            "full_img_split", "full_img_split_pick_red_original_rotation_tested_03_11_2026_per_img_dice_met.csv"),
  file.path(output_dir, "aug_lr_cs_loop", "original_rotation__pick_red__lr0.0001",
            "large_img_split", "large_img_split_pick_red_original_rotation_tested_03_11_2026_per_img_dice_met.csv")
)

jsons <- c(
  file.path(output_dir, "aug_lr_key_loop", "original_rotation__pick_red__lr0.0001",
            "full_img_split", "best_Unet_tail_pick_red_original_rotation_03132026.json"),
  file.path(output_dir, "aug_lr_cs_loop", "original_rotation__pick_red__lr0.0001",
            "full_img_split", "best_Unet_tail_pick_red_original_rotation_03112026.json"),
  file.path(output_dir, "aug_lr_cs_loop", "original_rotation__pick_red__lr0.0001",
            "large_img_split", "best_Unet_tail_pick_red_original_rotation_03112026.json")
)

res <- plot_cht_results_multi(
  dfs = dfs,
  json_paths = jsons,
  dataset_names = c("Keyence","Chem Screen", "Oversized\nChem Screen"),
  methods = c("keyence", "chem_screen", "chem_screen_large")
)

cht_seg_plot <- res$combined_plot

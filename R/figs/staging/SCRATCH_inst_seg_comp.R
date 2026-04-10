## purpose: comparing the different forms of instance segmenation on ground truth data + in training loop
average_cell_area <- own_dbs_cell_simplemetrics_df |>
  group_by(img_type) |>
  summarise(mean_cell_size = round(mean(area, na.rm = TRUE)), .groups = "drop")

#  1) Load + reshape + score
make_inst_stats <- function(
    filepaths,
    img_types = NULL,
    instance_types = c("cc","recop","fps"),
    file_col = "file",
    threshold_keep = 0.5
) {
  stopifnot(length(filepaths) > 0)
  if (is.null(img_types)) img_types <- tools::file_path_sans_ext(basename(filepaths))
  stopifnot(length(img_types) == length(filepaths))

  load_one <- function(path, img_type) {
    df <- readr::read_csv(path, show_col_types = FALSE) |> mutate(img_type = img_type)

    three_dfs <- purrr::map(instance_types, function(x) {
      tmp <- df |>
        dplyr::select(
          all_of(file_col), threshold, ends_with(x),
          rgb_to_grey, aug_type, thr_relative,
          minsize_frac_area, min_distance_frac_radius,
          img_type
        )

      # drop trailing _cc/_recop/_fps from metric columns only
      colnames(tmp) <- sub(paste0("_(?:", x, ")$"), "", colnames(tmp), perl = TRUE)

      tmp |>
        mutate(
          inst_type = x,
          recall = tp / (tp + fn),
          # if `ap` is actually precision at IoU=0.5 this is fine; otherwise consider using tp/fp for precision
          f1 = (2 * ap * recall) / (ap + recall)
        )
    })

    bind_rows(three_dfs) |>
      # optional: keep only your IoU threshold of interest
      filter(threshold == threshold_keep)
  }

  inst_met <- purrr::map2_dfr(filepaths, img_types, load_one)

  # per-image stats
  per_image <- inst_met |>
    group_by(
      img_type,
      threshold, inst_type, rgb_to_grey, aug_type, thr_relative,
      minsize_frac_area, min_distance_frac_radius,
      .data[[file_col]]
    ) |>
    summarise(
      tp = sum(tp, na.rm = TRUE),
      fp = sum(fp, na.rm = TRUE),
      fn = sum(fn, na.rm = TRUE),
      precision_img = if_else(tp + fp > 0, tp / (tp + fp), NA_real_),
      recall_img    = if_else(tp + fn > 0, tp / (tp + fn), NA_real_),
      f1_img        = if_else((2*tp + fp + fn) > 0, (2*tp) / (2*tp + fp + fn), NA_real_),
      .groups = "drop"
    )

  # overall stats (micro + macro)
  inst_stats <- per_image |>
    group_by(
      img_type,
      threshold, inst_type, rgb_to_grey, aug_type, thr_relative,
      minsize_frac_area, min_distance_frac_radius
    ) |>
    summarise(
      n_images = n(),
      tp = sum(tp, na.rm = TRUE),
      fp = sum(fp, na.rm = TRUE),
      fn = sum(fn, na.rm = TRUE),

      precision_total = if_else(tp + fp > 0, tp / (tp + fp), NA_real_),
      recall_total    = if_else(tp + fn > 0, tp / (tp + fn), NA_real_),
      f1_total        = if_else((2*tp + fp + fn) > 0, (2*tp) / (2*tp + fp + fn), NA_real_),

      precision_per_img = mean(precision_img, na.rm = TRUE),
      recall_per_img    = mean(recall_img, na.rm = TRUE),
      f1_per_img        = mean(f1_img, na.rm = TRUE),
      .groups = "drop"
    )

  list(inst_met = inst_met, per_image = per_image, inst_stats = inst_stats)
}


# ---- 2) Find best parameter combo, ignoring rgb_to_grey + aug_type ----
find_best_combo <- function(
    inst_stats,
    score_col = "f1_per_img",
    collapse = c("max", "mean"),
    top_n = 10
) {
  collapse <- match.arg(collapse)

  # define "combo" keys: everything except rgb_to_grey + aug_type
  combo_keys <- c(
    "threshold", "inst_type", "thr_relative",
    "minsize_frac_area", "min_distance_frac_radius"
  )

  # verify columns exist
  missing <- setdiff(c(combo_keys, score_col), colnames(inst_stats))
  if (length(missing)) stop("Missing columns in inst_stats: ", paste(missing, collapse = ", "))

  collapsed <- inst_stats |>
    group_by(across(all_of(combo_keys))) |>
    summarise(
      score = if (collapse == "max") max(.data[[score_col]], na.rm = TRUE) else mean(.data[[score_col]], na.rm = TRUE),
      n_variants = n(),  # how many (img_typoe, rgb_to_grey, aug_type) variants collapsed
      .groups = "drop"
    ) |>
    arrange(desc(score))

  list(
    best = head(collapsed, top_n),
    collapsed = collapsed
  )
}

base_p <- "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/instance_seg_comp"
paths <- c(
  file.path(base_p, "keyence_comp_inst_seg_AI_Manuscript_Images_040326.csv"),
  file.path(base_p, "chem_screen_comp_inst_seg_AI_Manuscript_Images_040226.csv"),
  file.path(base_p, "uw_comp_inst_seg_AI_Manuscript_Images_040226.csv")
)

img_types <- c("keyence",
               "chem_screen",
               "uw")

best_runs <- res$inst_stats |>
  group_by(img_type, inst_type) |>
  slice_max(order_by = f1_per_img, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(
    img_type, inst_type, threshold, rgb_to_grey, aug_type,
    thr_relative, minsize_frac_area, min_distance_frac_radius
  )

per_img_best <- res$per_image |>
  inner_join(
    best_runs,
    by = c(
      "img_type", "inst_type", "threshold", "rgb_to_grey", "aug_type",
      "thr_relative", "minsize_frac_area", "min_distance_frac_radius"
    )
  ) |>
  select(img_type, inst_type, file, f1_img)

per_wide <- per_img_best |>
  tidyr::pivot_wider(names_from = inst_type, values_from = f1_img) |>
  filter(!is.na(cc) & !is.na(recop) & !is.na(fps))

# --- paired Wilcoxon tests per img_type ---
paired_tests <- per_wide |>
  group_by(img_type) |>
  summarise(
    n = n(),
    p_cc_vs_recop  = wilcox.test(cc, recop, paired = TRUE, exact = FALSE)$p.value,
    p_cc_vs_fps    = wilcox.test(cc, fps, paired = TRUE, exact = FALSE)$p.value,
    p_recop_vs_fps = wilcox.test(recop, fps, paired = TRUE, exact = FALSE)$p.value,
    .groups = "drop"
  )

# --- long format + BH correction within each img_type ---
paired_tests_long <- paired_tests |>
  pivot_longer(starts_with("p_"), names_to = "comparison", values_to = "p") |>
  group_by(img_type) |>
  mutate(p_adj = p.adjust(p, method = "BH")) |>
  ungroup()

# --- stars label helper ---
p_to_stars <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "ns",
    p <= 0.001 ~ "***",
    p <= 0.01  ~ "**",
    p <= 0.05  ~ "*",
    TRUE ~ "ns"
  )
}

# --- bar summary (means ± SE) ---
sum_df <- per_img_best |>
  group_by(img_type, inst_type) |>
  summarise(
    n = sum(!is.na(f1_img)),
    mean_f1_img = mean(f1_img, na.rm = TRUE),
    se_f1 = dplyr::if_else(
      n > 1,
      tidyr::replace_na(sd(f1_img, na.rm = TRUE), 0) / sqrt(n),
      0
    ),
    .groups = "drop"
  )

sum_df <- sum_df |>
  left_join(average_cell_area, by = "img_type")

# --- base y for bracket placement (per facet) ---
y_base <- sum_df |>
  group_by(img_type) |>
  summarise(ymax = max(mean_f1_img + se_f1, na.rm = TRUE), .groups = "drop")

# --- annotation df for ggpubr ---
p_annot <- paired_tests_long |>
  mutate(
    group1 = case_when(
      comparison == "p_cc_vs_recop"  ~ "cc",
      comparison == "p_cc_vs_fps"    ~ "cc",
      comparison == "p_recop_vs_fps" ~ "recop"
    ),
    group2 = case_when(
      comparison == "p_cc_vs_recop"  ~ "recop",
      comparison == "p_cc_vs_fps"    ~ "fps",
      comparison == "p_recop_vs_fps" ~ "fps"
    ),
    label = p_to_stars(p_adj)
  ) |>
  left_join(y_base, by = "img_type") |>
  group_by(img_type) |>
  mutate(y.position = (ymax + row_number() * 0.05) + 0.1) |>
  ungroup()

method_levels <- c("cc", "recop", "fps")

sum_df <- sum_df |>
  mutate(inst_type = factor(inst_type, levels = method_levels))

facet_area_labs <- average_cell_area |>
  mutate(
    facet_lab = paste0(
      short_dataset_map[img_type],
      "\nμ area ", mean_cell_size, "px²"
      )
  ) |>
  select(img_type, facet_lab) |>
  tibble::deframe()

SCRATCH_inst_seg_comp <- ggplot(sum_df, aes(x = inst_type, y = mean_f1_img, fill = img_type)) +
  geom_col(
    width = 0.7,
    colour = "black", linewidth = 0.2
  ) +
  geom_errorbar(
    aes(ymin = mean_f1_img - se_f1, ymax = mean_f1_img + se_f1),
    width = 0.2
  ) +
  facet_wrap(~ img_type, labeller = as_labeller(facet_area_labs)) +
  ggpubr::stat_pvalue_manual(
    p_annot,
    label = "label",
    xmin = "group1",
    xmax = "group2",
    y.position = "y.position",
    tip.length = 0.01,
    size = 5,
    inherit.aes = FALSE
  ) +
  labs(x = "Method", y = "Mean F1 per image (±SE)") +
  scale_x_discrete(labels = inst_label_map) +
  gen_ds_patch_theme +
  theme(
    legend.position = "none",
    axis.text.x = element_text(size = 9, angle = -45, hjust = 0, vjust = 1),
    plot.margin = margin(r = margin_spacer_right(sum_df$inst_type))
  ) +
  scale_fill_manual(values = method_color_map, guide = "none") +
  scale_y_continuous(
    limits = c(0, 1.25),
    breaks = c(0.25, 0.50, 0.75, 1.00)
  )



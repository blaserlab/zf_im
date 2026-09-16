average_cell_area <- own_dbs_cell_simplemetrics_df |>
  group_by(img_type) |>
  summarise(mean_cell_size = round(mean(area, na.rm = TRUE)), .groups = "drop")

dataset_levels <- c("keyence", "chem_screen", "uw")
inst_levels <- c("recop", "cc", "fps")

make_inst_plot_data <- function(inst_obj, average_cell_area = NULL) {

  sum_df <- inst_obj$sum_df |>
    dplyr::mutate(
      img_type = factor(img_type, levels = dataset_levels),
      inst_type = factor(inst_type, levels = inst_levels)
    )

  p_annot <- inst_obj$p_annot |>
    dplyr::mutate(
      img_type = factor(img_type, levels = dataset_levels),
      group1 = factor(group1, levels = inst_levels),
      group2 = factor(group2, levels = inst_levels)
    )

  facet_area_labs <- NULL

  if (!is.null(average_cell_area)) {
    facet_area_labs <- average_cell_area |>
      dplyr::mutate(
        img_type = factor(img_type, levels = dataset_levels),
        facet_lab = paste0(
          short_dataset_map[as.character(img_type)],
          "\nμ area ", mean_cell_size, "px²"
        )
      ) |>
      dplyr::arrange(img_type) |>
      dplyr::mutate(img_type = as.character(img_type)) |>
      dplyr::select(img_type, facet_lab) |>
      tibble::deframe()
  }

  list(
    sum_df = sum_df,
    p_annot = p_annot,
    facet_area_labs = facet_area_labs
  )
}
### what is the actual combination of thresholding shared
find_best_combo_from_obj <- function(
    inst_obj,
    score_col = "f1_per_img",
    collapse = c("max", "mean"),
    top_n = 10
) {
  collapse <- match.arg(collapse)
  inst_stats <- inst_obj$inst_stats

  combo_keys <- c(
    "threshold", "inst_type", "thr_relative",
    "minsize_frac_area", "min_distance_frac_radius"
  )

  missing <- setdiff(c(combo_keys, score_col), colnames(inst_stats))
  if (length(missing)) stop("Missing columns in inst_stats: ", paste(missing, collapse = ", "))

  collapsed <- inst_stats |>
    dplyr::group_by(dplyr::across(dplyr::all_of(combo_keys))) |>
    dplyr::summarise(
      score = if (collapse == "max") {
        max(.data[[score_col]], na.rm = TRUE)
      } else {
        mean(.data[[score_col]], na.rm = TRUE)
      },
      n_variants = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(score))

  list(
    best = head(collapsed, top_n),
    collapsed = collapsed
  )
}



plot_inst_seg_summary <- function(inst_obj, average_cell_area = NULL) {

  plot_obj <- make_inst_plot_data(
    inst_obj,
    average_cell_area = average_cell_area
  )

  plot_df <- plot_obj$sum_df

  ggplot(plot_df, aes(x = inst_type, y = mean_f1_img, fill = img_type)) +
    geom_col(width = 0.8, colour = "black", linewidth = 0.2, alpha = 0.6) +
    geom_errorbar(
      aes(ymin = mean_f1_img - se_f1, ymax = mean_f1_img + se_f1),
      width = 0.14,
      linewidth = 0.3
    ) +
    facet_wrap(
      ~ img_type,
      labeller = if (!is.null(plot_obj$facet_area_labs)) {
        as_labeller(plot_obj$facet_area_labs)
      } else {
        "label_value"
      },
      nrow = 1,
      drop = FALSE
    ) +
    ggpubr::stat_pvalue_manual(
      plot_obj$p_annot,
      label = "label",
      xmin = "group1",
      xmax = "group2",
      y.position = "y.position",
      tip.length = 0.008,
      size = 4.2,
      inherit.aes = FALSE
    ) +
    labs(x = NULL, y = "Mean F1 per image") +
    scale_x_discrete(labels = inst_label_map) +
    scale_fill_manual(values = method_color_map, guide = "none") +
    scale_y_continuous(
      limits = c(0, 1.25),
      breaks = c(0.25, 0.50, 0.75, 1.00),
      expand = expansion(mult = c(0, 0.02))
    ) +
    gen_ds_patch_theme +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = element_blank(),
      panel.spacing.x = unit(0.4, "lines"),
      panel.spacing.y = unit(0.2, "lines"),
      plot.margin = margin(r = 20)
    )
}

inst_seg_comp <- plot_inst_seg_summary(
  inst_comparision_obj_upd_uw_loading,
  average_cell_area = average_cell_area
)

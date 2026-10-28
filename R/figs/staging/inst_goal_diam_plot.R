main <- function() {
  diam_color_map <- c(
    "Original\nScale" = "#4C78A8",
    "Resized to\n15-px Diam" = "#59A14F"
  )

  diam_set <- inst_comparision_obj_goal_fifteen$per_image |>
    dplyr::mutate(goal_diameter = "Resized to\n15-px Diam")

  nodiam_set <- inst_comparision_obj_upd_uw_loading$per_image |>
    dplyr::filter(img_type %in% c("keyence", "chem_screen")) |>
    dplyr::mutate(goal_diameter = "Original\nScale")

  match_cols <- c(
    "rgb_to_grey",
    "aug_type",
    "thr_relative",
    "minsize_frac_area",
    "min_distance_frac_radius"
  )

  diam_param_set <- diam_set |>
    dplyr::distinct(dplyr::across(dplyr::all_of(match_cols)))

  nodiam_set_matched <- nodiam_set |>
    dplyr::semi_join(diam_param_set, by = match_cols)

  plot_df <- dplyr::bind_rows(
    diam_set,
    nodiam_set_matched
  ) |>
    dplyr::mutate(
      goal_diameter = factor(
        goal_diameter,
        levels = c("Original\nScale", "Resized to\n15-px Diam")
      ),
      img_type = factor(img_type, levels = c("keyence", "chem_screen")),
      inst_type = factor(inst_type, levels = c("recop", "cc", "fps"))
    )

  mean_df <- plot_df |>
    dplyr::group_by(goal_diameter, img_type, inst_type) |>
    dplyr::summarise(
      n = sum(!is.na(f1_img)),
      mean_value = mean(f1_img, na.rm = TRUE),
      se = stats::sd(f1_img, na.rm = TRUE) / sqrt(n),
      ymin = mean_value - se,
      ymax = mean_value + se,
      .groups = "drop"
    )

  pd <- ggplot2::position_dodge(width = 0.8)
  pj <- ggplot2::position_jitterdodge(
    jitter.width = 0.18,
    dodge.width = 0.8
  )

  inst_goal_diam_plot <- ggplot2::ggplot() +
    ggplot2::geom_col(
      data = mean_df,
      ggplot2::aes(
        x = inst_type,
        y = mean_value,
        fill = goal_diameter
      ),
      alpha = 0.55,
      color = "black",
      width = 0.60,
      position = pd
    ) +
    ggplot2::geom_point(
      data = plot_df,
      ggplot2::aes(
        x = inst_type,
        y = f1_img,
        fill = goal_diameter
      ),
      shape = 21,
      color = "black",
      size = 0.5,
      alpha = 0.25,
      position = pj
    ) +
    ggplot2::geom_errorbar(
      data = mean_df,
      ggplot2::aes(
        x = inst_type,
        ymin = ymin,
        ymax = ymax,
        group = goal_diameter
      ),
      width = 0.18,
      linewidth = 0.5,
      color = "black",
      position = pd
    ) +
    ggplot2::facet_wrap(
      ~ img_type,
      nrow = 1,
      labeller = ggplot2::as_labeller(short_dataset_map)
    ) +
    ggplot2::scale_x_discrete(
      labels = inst_label_map,
      expand = ggplot2::expansion(add = 0.5)
    ) +
    ggplot2::scale_fill_manual(values = diam_color_map) +
    ggplot2::labs(
      x = NULL,
      y = "Per-image F1",
      fill = "Image\nRescaling"
    ) +
    theme_x30 +
    ggplot2::theme(
      legend.position = "top",
      plot.margin = ggplot2::margin(t = 5.5, r = 30, b = 5.5, l = 5.5),
      aspect.ratio = 0.8
    ) +
    cowplot::panel_border()

  return(inst_goal_diam_plot)
}

inst_goal_diam_plot <- main()
inst_goal_diam_plot

rm(main)

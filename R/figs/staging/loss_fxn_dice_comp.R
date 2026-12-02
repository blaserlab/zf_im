main <- function() {
  filtered_metrics <- own_hspc_metrics_all |>
    dplyr::filter(learning_rate == 0.0005,
                  aug_type == "original",
                  rgb_to_grey == "pick_red")

  best_runs <- filtered_metrics |>
    dplyr::group_by(
      dataset,
      loss_function,
      loss_cht_only,
      loss_weightmap_use,
      learning_rate,
      aug_type,
      rgb_to_grey,
      best_json_path
    ) |>
    dplyr::summarise(max_test_dc = max(test_dc, na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::group_by(dataset, loss_function) |>
    dplyr::slice_max(max_test_dc, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()

  loss_label_map <- setNames(
    paste0(
      "<span style='color: ",
      loss_color_map[names(loss_fxn_map)],
      ";'>",
      loss_fxn_map,
      "</span>"
    ),
    names(loss_fxn_map)
  )

  loss_fxn_dice_comp <- filtered_metrics |>
    mutate(dataset = factor(dataset, levels = c("keyence", "chem_screen", "combined"))) |>
    dplyr::semi_join(
      best_runs,
      by = c(
        "dataset",
        "loss_function",
        "loss_cht_only",
        "loss_weightmap_use",
        "learning_rate",
        "aug_type",
        "rgb_to_grey",
        "best_json_path"
      )
    ) |>
    ggplot(aes(x = epochs_list, y = test_dc, color = loss_function)) +
    scale_color_manual(values = loss_color_map, labels = loss_label_map) +
    ggplot2::geom_line() +
    ggplot2::facet_wrap( ~ dataset,
                         scales = "free_x",
                         labeller = as_labeller(short_dataset_map)) +
    labs(x = "Epoch", y = "Test DICE", color = "Loss Fxn") +
    guides(color = guide_legend(override.aes = list(
      linetype = 0, linewidth = 0
    ))) +
    theme(
      legend.position    = "top",
      legend.text        = ggtext::element_markdown(),
      legend.key         = element_blank(),
      legend.key.width   = unit(0, "cm"),
      legend.spacing.x   = unit(0.05, "cm"),
      legend.margin      = margin(0, 0, 0, 0),
      aspect.ratio = 0.8
    ) +
    theme_x30 +
    panel_border()

  return(loss_fxn_dice_comp)
}

loss_fxn_dice_comp <- main()

rm(main)

# bwb reviewed.
# removed globals

CHOSEN_CUTOFF <- 2048

cs_sum <- own_dbs_image_simplemetrics_df |>
  dplyr::filter(seg_and_json == TRUE) |>
  dplyr::mutate(max_hw = pmax(height, width)) |>
  dplyr::filter(img_type == "chem_screen") |>
  dplyr::summarise(
    p50 = quantile(max_hw, 0.50, na.rm = TRUE),
    p75 = quantile(max_hw, 0.75, na.rm = TRUE),
    p80 = quantile(max_hw, 0.80, na.rm = TRUE),
    p85 = quantile(max_hw, 0.85, na.rm = TRUE),
    p90 = quantile(max_hw, 0.90, na.rm = TRUE),
    p95 = quantile(max_hw, 0.95, na.rm = TRUE),
    p99 = quantile(max_hw, 0.99, na.rm = TRUE)
  ) |>
  dplyr::mutate(
    dplyr::across(dplyr::everything(), ~ ceiling(.x / 16) * 16)
  )

cutoff_percentile_df <- cs_sum |>
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = "percentile",
    values_to = "tail_split_cutoff"
  ) |>
  dplyr::mutate(
    tail_split_cutoff = as.numeric(tail_split_cutoff),
    percentile_label = paste0(readr::parse_number(percentile), "th")
  ) |>
  dplyr::semi_join(
    cs_cutoff_metrics |>
      dplyr::distinct(tail_split_cutoff) |>
      dplyr::mutate(tail_split_cutoff = as.numeric(tail_split_cutoff)),
    by = "tail_split_cutoff"
  ) |>
  dplyr::arrange(tail_split_cutoff, percentile) |>
  dplyr::group_by(tail_split_cutoff) |>
  dplyr::summarise(
    percentile_label = paste(percentile_label, collapse = ", "),
    .groups = "drop"
  )

chosen_cutoff <- 2048

cutoff_color_map <- c(
  "Opera Phenix\n(below cutoff)" = "#B8860B",
  "Oversized\nOpera Phenix\n(above cutoff)" = "#533c05"
)

line_type_map <- c(
  "Opera Phenix\n(below cutoff)" = "solid",
  "Oversized\nOpera Phenix\n(above cutoff)" = "dashed"
)

plot_df <- cs_cutoff_metrics |>
  dplyr::mutate(
    metric = dplyr::recode(
      metric,
      cell_detected_frac = "% HSPCs in Pred CHT",
      single_dice = "CHT Dice"
    ),
    metric = factor(
      metric,
      levels = c("CHT Dice", "% HSPCs in Pred CHT")
    ),
    dataset = dplyr::recode(
      split_size,
      normal = "Opera Phenix\n(below cutoff)",
      large = "Oversized\nOpera Phenix\n(above cutoff)"
    ),
    dataset = factor(
      dataset,
      levels = c("Opera Phenix\n(below cutoff)", "Oversized\nOpera Phenix\n(above cutoff)")
    )
  )

percentile_label_df <- tidyr::expand_grid(
  metric = levels(plot_df$metric),
  cutoff_percentile_df
) |>
  dplyr::mutate(
    metric = factor(metric, levels = levels(plot_df$metric)),
    y_pos = 0.06
  )

cht_cutoff <- ggplot2::ggplot(
  plot_df,
  ggplot2::aes(
    x = tail_split_cutoff,
    y = mean_score,
    color = dataset,
    group = dataset,
    linetype  = dataset
  )
) +
  ggplot2::geom_vline(
    data = cutoff_percentile_df,
    ggplot2::aes(xintercept = tail_split_cutoff),
    inherit.aes = FALSE,
    linewidth = 0.25,
    color = "grey45"
  ) +
  ggplot2::geom_vline(
    xintercept = CHOSEN_CUTOFF,
    linetype = "dotted",
    color = "black"
  ) +
  ggplot2::geom_line(linewidth = 0.4) +
  ggplot2::geom_point(size = 1.8) +
  ggplot2::geom_errorbar(
    ggplot2::aes(
      ymin = mean_score - se_score,
      ymax = mean_score + se_score
    ),
    width = 40,
    linewidth = 0.25
  ) +
  ggplot2::geom_text(
    data = percentile_label_df,
    ggplot2::aes(
      x = tail_split_cutoff,
      y = y_pos,
      label = percentile_label
    ),
    inherit.aes = FALSE,
    angle = 90,
    hjust = 0,
    size = 2.5,
    color = "grey20"
  ) +
  ggplot2::facet_wrap(~ metric, ncol = 1) +
  ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(mult = c(0.02, 0.04))
  ) +
  ggplot2::coord_cartesian(ylim = c(0, 1)) +
  ggplot2::labs(
    x = "Training cutoff",
    y = "Mean tuning-set score",
    color = "Split by Max Dim"
  ) +
  ggplot2::scale_color_manual(
    name = "Split by max dimension",
    values = cutoff_color_map
  ) +
  ggplot2::scale_linetype_manual(
    name = "Split by max dimension",
    values = line_type_map
  ) +
  ggplot2::theme(
    legend.key.width = grid::unit(1.2, "cm")
  ) +
  theme_x30

# NOTE: CHOSEN_CUTOFF is deliberately not removed here. It is used inside
# geom_vline(xintercept = CHOSEN_CUTOFF, ...) above, which is fine on its own
# (xintercept is evaluated eagerly), but own_db_hw_scatter.R references it
# inside aes() (lazy tidy evaluation) and the two scripts are sourced into the
# same environment in sup_cht_train.R -- removing CHOSEN_CUTOFF here would
# break own_db_hw_scatter's plot when it is later rendered/saved.
rm(
  cs_sum, cutoff_percentile_df, chosen_cutoff,
  cutoff_color_map, line_type_map, plot_df, percentile_label_df
)

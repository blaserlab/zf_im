# Training cost (GPU-GB-hours) for every generalist method/dataset/input-type,
# shown on a log10 scale relative to the U-Net pipeline's own training cost
# (HSPC segmentation training + whatever CHT segmentation training it needs).

main <- function() {
  # data processing ---------------------------------------------------------

  hspc_cost_summary <- bind_rows(own_met_summary, met_summary_gen_swp)

  # GPU-GB-hours spent training the CHT (root) segmentation model(s) each
  # dataset's pipeline depends on (chem_screen needs the base and "large" models;
  # combined needs all three).
  cht_setup_cost <- tribble(
    ~dataset,      ~source_dataset, ~source_variant,
    "keyence",     "keyence",       "cht_seg",
    "chem_screen", "chem_screen",   "cht_seg",
    "chem_screen", "chem_screen",   "cht_seg_large",
    "combined",    "keyence",       "cht_seg",
    "combined",    "chem_screen",   "cht_seg",
    "combined",    "chem_screen",   "cht_seg_large"
  ) |>
    left_join(
      cht_seg_training_rt_df |>
        filter(method == "u_net", !is.na(epoch_seconds), !is.na(gpu_vram_peak_gb)) |>
        mutate(across(c(dataset, variant), as.character)) |>
        summarise(
          gpu_gb_hours = sum(gpu_vram_peak_gb * epoch_seconds) / 3600,
          .by = c(dataset, variant)
        ),
      by = c("source_dataset" = "dataset", "source_variant" = "variant")
    ) |>
    summarise(
      cht_setup_gpu_gb_hours = sum(replace_na(gpu_gb_hours, 0)),
      .by = dataset
    )

  # HSPC segmentation training cost per dataset, by method and input type
  hspc_cost <- hspc_cost_summary |>
    filter(
      method != "interhuman",
      !is.na(dataset), !is.na(variant), !is.na(gpu_gb_hours)
    ) |>
    mutate(across(c(method, dataset, variant), as.character)) |>
    mutate(
      input_type = if_else(variant == "cht", "cht_crop", variant)
    ) |>
    # own_method is the U-Net pipeline (all variants summed); generalists are
    # restricted to the plotted variants (drops "no_scale")
    filter(method == "own_method" | variant %in% setdiff(variants, "no_scale")) |>
    mutate(input_type = if_else(method == "own_method", "own_method", input_type)) |>
    filter(input_type %in% c("own_method", input_type_order)) |>
    summarise(
      hspc_gpu_gb_hours = sum(gpu_gb_hours),
      .by = c(method, dataset, input_type)
    )

  unet_pipeline_cost <- hspc_cost |>
    filter(method == "own_method") |>
    left_join(cht_setup_cost, by = "dataset") |>
    mutate(unet_pipeline_gpu_gb_hours = hspc_gpu_gb_hours + replace_na(cht_setup_gpu_gb_hours, 0)) |>
    select(dataset, unet_pipeline_gpu_gb_hours)

  stopifnot(all(c("keyence", "combined", "chem_screen") %in% unet_pipeline_cost$dataset))

  # Generalists add the CHT setup cost only when their input type needs a CHT model.
  # The U-Net pipeline always includes it.
  cost_df <- hspc_cost |>
    left_join(cht_setup_cost, by = "dataset") |>
    mutate(
      uses_cht_setup = method == "own_method" | input_type %in% c("cht_crop", "patchwise"),
      workflow_gpu_gb_hours = hspc_gpu_gb_hours +
        if_else(uses_cht_setup, replace_na(cht_setup_gpu_gb_hours, 0), 0)
    ) |>
    left_join(unet_pipeline_cost, by = "dataset") |>
    mutate(relative_cost = workflow_gpu_gb_hours / unet_pipeline_gpu_gb_hours) |>
    filter(is.finite(relative_cost), relative_cost > 0)

  # axis ordering and bar layout ---------------------------------------------

  bar_width <- 0.65
  method_group_gap <- 0.25

  generalists <- setdiff(unique(cost_df$method), "own_method")

  # generalists in method_order first, anything unlisted after
  method_levels <- c(
    "own_method",
    intersect(method_order, generalists),
    setdiff(generalists, method_order)
  )
  input_levels <- c("own_method", input_type_order)

  method_labels <- c(method_label_map, own_method = "U-Net pipeline")
  input_labels <- c(own_method = "U-Net pipeline", input_type_label_map)

  input_colors <- c(
    own_method = variant_color_map[["own_method"]],
    full_img   = variant_color_map[["full_img"]],
    cht_crop   = variant_color_map[["cht"]],
    patchwise  = variant_color_map[["patchwise"]]
  )

  plot_df <- cost_df |>
    mutate(
      dataset = factor(dataset, levels = c("keyence", "combined", "chem_screen")),
      method = factor(method, levels = method_levels),
      input_type = factor(input_type, levels = input_levels),
      plot_y = log10(workflow_gpu_gb_hours)
    ) |>
    filter(is.finite(plot_y))

  # Manual x positions (rather than position_dodge) so methods with different
  # numbers of bars (one U-Net bar vs. three per generalist) get evenly-spaced
  # groups with a consistent gap.
  axis_layout <- plot_df |>
    distinct(method, input_type) |>
    count(method, name = "n_bars") |>
    arrange(method) |>
    mutate(
      method_lab = recode(as.character(method), !!!method_labels),
      group_width = n_bars * bar_width,
      group_start = cumsum(lag(group_width + method_group_gap, default = 0)),
      x_break = group_start + group_width / 2
    )

  plot_df <- plot_df |>
    left_join(select(axis_layout, method, group_start), by = "method") |>
    mutate(
      bar_index = dense_rank(as.integer(input_type)),
      .by = method
    ) |>
    mutate(x_pos = group_start + (bar_index - 0.5) * bar_width)

  y_major_breaks <- seq(
    min(0, floor(min(plot_df$plot_y))),
    ceiling(max(plot_df$plot_y))
  )
  y_minor_breaks <- setdiff(
    seq(min(y_major_breaks), max(y_major_breaks), by = 0.5),
    y_major_breaks
  )

  # plot --------------------------------------------------------------------

  gpu_cost_barplot <- ggplot(plot_df, aes(x = x_pos, y = plot_y, fill = input_type)) +
    geom_col(width = bar_width, alpha = 0.9, color = "black", linewidth = 0.5) +
    facet_grid(. ~ dataset, labeller = as_labeller(short_dataset_map)) +
    scale_x_continuous(
      breaks = axis_layout$x_break,
      labels = axis_layout$method_lab,
      expand = expansion(add = bar_width * 0.6)
    ) +
    scale_y_continuous(
      breaks = y_major_breaks,
      minor_breaks = y_minor_breaks,
      labels = scales::label_number(accuracy = 1),
      expand = expansion(mult = c(0, 0.08))
    ) +
    scale_fill_manual(
      values = input_colors,
      breaks = input_levels,
      labels = unname(input_labels[input_levels]),
      name = "Training configuration",
      drop = FALSE
    ) +
    guides(fill = guide_legend(nrow = 1, byrow = TRUE, override.aes = list(alpha = 1))) +
    labs(
      x = NULL,
      y = expression("Training resource use " * "(" * log[10] * "(GPU-GB-hours))")
    ) +
    theme(
      legend.position = "top",
      legend.direction = "horizontal",
      legend.title = element_text(size = 7.5, face = "bold"),
      legend.text = element_text(size = 7.5),
      legend.key.size = unit(8, "pt"),
      legend.spacing.x = unit(5, "pt"),
      axis.text.y = element_text(size = 7),
      axis.title.y = element_text(size = 8),
    ) +
    theme_x30 +
    cowplot::panel_border()

  return(gpu_cost_barplot)
}

gpu_cost_barplot <- main()

rm(main)

metrics_tbl <- as_tibble(gen_comp_pw_full_img_met_df)

method_label_cols <- setNames(
  paste0(
    "<span style='color:", method_color_map[names(method_label_map)], ";'>",
    method_label_map,
    "</span>"
  ),
  names(method_label_map)
)

variant_metrics_tbl_noscale <- full_img_ns_met_df |>
  mutate(variant = "no_scale") |>
  filter(variant %in% variants, method != "interhuman") |>
  mutate(plot_variant = variant)

variant_metrics_tbl_scale <- gen_comp_pw_full_img_met_df |>
  filter(variant %in% variants, method != "interhuman") |>
  mutate(plot_variant = variant)

shared_cols <- intersect(
  names(variant_metrics_tbl_scale),
  names(variant_metrics_tbl_noscale)
)

variant_metrics_tbl <- bind_rows(
  variant_metrics_tbl_scale |> select(all_of(shared_cols)),
  variant_metrics_tbl_noscale |> select(all_of(shared_cols))
)

interhuman_metrics_tbl <- gen_comp_pw_full_img_met_df |>
  filter(method == "interhuman") |>
  mutate(
    plot_variant = "interhuman",
    method = "interhuman"
  )

own_method_metrics_tbl <- best_current_own_runs |>
  mutate(
    plot_variant = "own_method",
    method = "own_method"
  )

plot_metrics_tbl <- bind_rows(
  interhuman_metrics_tbl,
  own_method_metrics_tbl,
  variant_metrics_tbl
) |>
  select(file, method, dataset, plot_variant, f1) |>
  mutate(
    method = factor(
      method,
      levels = c(
        "interhuman",
        "own_method",
        setdiff(intersect(method_order, unique(method)), c("interhuman", "own_method"))
      )
    ),
    dataset = factor(dataset, levels = intersect(dataset_order, unique(dataset))),
    plot_variant = factor(plot_variant, levels = c("interhuman", "own_method", variants))
  )


box_dodge <- position_dodge(width = 0.75)

point_dodge <- position_jitterdodge(
  jitter.width = 0.2,
  dodge.width = 0.75
)

f1_across_variants <- bind_rows(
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
    dataset = factor(dataset, levels = dataset_order)
  ) |>
  ggplot(
    aes(
      x = method,
      y = f1,
      fill = plot_variant,
      colour = plot_variant,
      group = interaction(method, plot_variant)
    )
  ) +
  geom_violin(
    position = box_dodge,
    width = 0.9,
    fill = NA,
    linewidth = 0.4,
    trim = TRUE
  ) +
  geom_point(
    shape = 21,
    colour = "black",
    stroke = 0.2,
    alpha = 0.2,
    size = 2,
    position = point_dodge
  ) +
  geom_boxplot(
    position = box_dodge,
    width = 0.4,
    outlier.shape = NA,
    linewidth = 0.3,
    fill = NA,
    colour = "black"
  ) +
  facet_grid(
    . ~ dataset,
    scales = "free_x",
    space = "free_x",
    labeller = labeller(
      dataset = as_labeller(short_dataset_map)
    )
  ) +
  scale_x_discrete(labels = method_label_cols, drop = TRUE) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_fill_manual(
    values = variant_color_map,
    breaks = c("interhuman", variants),
    labels = c("Interhuman", unname(variant_label_map[variants])),
    drop = FALSE
  ) +
  scale_colour_manual(
    values = variant_color_map,
    breaks = c("interhuman", variants),
    labels = c("Interhuman", unname(variant_label_map[variants])),
    drop = FALSE
  ) +
  labs(
    x = NULL,
    y = "F1 @ IoU ≥ 0.5",
    fill = NULL,
    colour = NULL
  ) +
  guides(
    colour = "none",
    fill = guide_legend(override.aes = list(alpha = 1))
  ) +
  theme(
    legend.position = "top",
    axis.text.x = ggtext::element_markdown(angle = -30, hjust = 0, vjust = 1),
    plot.margin = margin(t = 0, r = 25, b = 0, l = 5.5)
  ) +
  cowplot::panel_border(color = "grey60", size = 0.8)


make_f1_across_variants_readable_compressed <- function(
    gen_comp_pw_full_img_met_df,
    full_img_ns_met_df,
    best_current_own_runs,
    variants,
    method_order,
    dataset_order,
    method_label_map,
    variant_label_map,
    variant_color_map,
    short_dataset_map,
    method_color_map = NULL,
    exclude_variants = NULL,
    include_interhuman_combined = TRUE,
    y_limits = c(0, 1),

    # spacing controls
    generalist_variant_spread = 0.44,
    human_x = 1.00,
    own_x = 1.55,
    first_generalist_x = 2.60,
    generalist_step = 1.00,

    # point/box controls
    jitter_width = 0.035,
    point_size = 1.45,
    point_alpha = 0.78,
    point_stroke = 0.20,
    box_alpha = 0.20,
    box_width = 0.22,

    # theme controls
    right_margin_pt = 25,
    return_data = FALSE
) {

  variants_plot <- setdiff(variants, exclude_variants)

  variant_metrics_tbl_noscale <- full_img_ns_met_df |>
    dplyr::mutate(variant = "no_scale") |>
    dplyr::filter(
      variant %in% variants_plot,
      method != "interhuman"
    ) |>
    dplyr::mutate(plot_variant = variant)

  variant_metrics_tbl_scale <- gen_comp_pw_full_img_met_df |>
    dplyr::filter(
      variant %in% variants_plot,
      method != "interhuman"
    ) |>
    dplyr::mutate(plot_variant = variant)

  shared_cols <- intersect(
    names(variant_metrics_tbl_scale),
    names(variant_metrics_tbl_noscale)
  )

  variant_metrics_tbl <- dplyr::bind_rows(
    variant_metrics_tbl_scale |>
      dplyr::select(dplyr::all_of(shared_cols)),
    variant_metrics_tbl_noscale |>
      dplyr::select(dplyr::all_of(shared_cols))
  )

  interhuman_metrics_tbl <- gen_comp_pw_full_img_met_df |>
    dplyr::filter(method == "interhuman") |>
    dplyr::mutate(
      plot_variant = "interhuman",
      method = "interhuman"
    )

  own_method_metrics_tbl <- best_current_own_runs |>
    dplyr::mutate(
      plot_variant = "own_method",
      method = "own_method"
    )

  plot_metrics_tbl <- dplyr::bind_rows(
    interhuman_metrics_tbl,
    own_method_metrics_tbl,
    variant_metrics_tbl
  ) |>
    dplyr::select(file, method, dataset, plot_variant, f1) |>
    dplyr::mutate(
      method = as.character(method),
      dataset = as.character(dataset),
      plot_variant = as.character(plot_variant)
    )

  if (include_interhuman_combined) {
    plot_metrics_tbl <- dplyr::bind_rows(
      plot_metrics_tbl,
      plot_metrics_tbl |>
        dplyr::filter(
          method == "interhuman",
          dataset %in% c("keyence", "chem_screen")
        ) |>
        dplyr::mutate(dataset = "combined")
    )
  }

  method_order_plot <- c(
    "interhuman",
    "own_method",
    setdiff(method_order, c("interhuman", "own_method"))
  )

  method_order_plot <- intersect(
    method_order_plot,
    unique(plot_metrics_tbl$method)
  )

  method_label_plot <- c(
    interhuman = "Human agreement",
    own_method = "U-Net HSPC Model",
    method_label_map
  )

  variant_order_plot <- c(
    "interhuman",
    "own_method",
    variants_plot
  )

  variant_order_plot <- intersect(
    variant_order_plot,
    unique(plot_metrics_tbl$plot_variant)
  )

  variant_label_plot <- c(
    interhuman = "Human agreement",
    own_method = "U-Net HSPC Model",
    variant_label_map
  )

  own_method_col <- if (
    !is.null(method_color_map) &&
    "own_method" %in% names(method_color_map)
  ) {
    unname(method_color_map["own_method"])
  } else {
    "grey30"
  }

  variant_color_plot <- c(
    interhuman = "grey65",
    own_method = own_method_col,
    variant_color_map[variants_plot]
  )

  variant_color_plot <- variant_color_plot[
    names(variant_color_plot) %in% variant_order_plot
  ]

  missing_cols <- variant_order_plot[
    !variant_order_plot %in% names(variant_color_plot) |
      is.na(variant_color_plot[variant_order_plot])
  ]

  if (length(missing_cols) > 0) {
    stop(
      "Missing colors for plot_variant values: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  plot_metrics_tbl <- plot_metrics_tbl |>
    dplyr::filter(
      method %in% method_order_plot,
      plot_variant %in% variant_order_plot
    ) |>
    dplyr::mutate(
      method = factor(method, levels = method_order_plot),
      dataset = factor(
        dataset,
        levels = intersect(dataset_order, unique(dataset))
      ),
      plot_variant = factor(plot_variant, levels = variant_order_plot)
    )

  generalist_methods <- setdiff(
    method_order_plot,
    c("interhuman", "own_method")
  )

  generalist_x <- stats::setNames(
    first_generalist_x +
      (seq_along(generalist_methods) - 1) * generalist_step,
    generalist_methods
  )

  x_base_map <- c(
    interhuman = human_x,
    own_method = own_x,
    generalist_x
  )

  generalist_variants <- setdiff(
    variant_order_plot,
    c("interhuman", "own_method")
  )

  generalist_offsets <- if (length(generalist_variants) <= 1) {
    stats::setNames(0, generalist_variants)
  } else {
    stats::setNames(
      seq(
        from = -generalist_variant_spread / 2,
        to = generalist_variant_spread / 2,
        length.out = length(generalist_variants)
      ),
      generalist_variants
    )
  }

  variant_offsets <- c(
    interhuman = 0,
    own_method = 0,
    generalist_offsets
  )

  plot_metrics_tbl <- plot_metrics_tbl |>
    dplyr::mutate(
      x_base = unname(x_base_map[as.character(method)]),
      x_offset = unname(variant_offsets[as.character(plot_variant)]),
      x_offset = dplyr::if_else(
        as.character(method) == "stardist",
        x_offset * 1.45,
        x_offset
      ),

      x_pos = x_base + x_offset
    )

  x_breaks <- unname(x_base_map[method_order_plot])
  x_labels <- unname(method_label_plot[method_order_plot])

  p <- ggplot2::ggplot(
    plot_metrics_tbl,
    ggplot2::aes(
      x = x_pos,
      y = f1,
      fill = plot_variant,
      group = interaction(method, plot_variant)
    )
  ) +
    ggplot2::geom_point(
      ggplot2::aes(
        x = x_pos,
        y = f1,
        fill = plot_variant
      ),
      position = ggplot2::position_jitter(
        width = jitter_width,
        height = 0,
        seed = 1
      ),
      shape = 21,
      colour = "black",
      stroke = point_stroke,
      alpha = point_alpha,
      size = point_size
    ) +
    ggplot2::geom_boxplot(
      width = box_width,
      outlier.shape = NA,
      alpha = box_alpha,
      linewidth = 0.35,
      colour = "black"
    ) +
    ggplot2::facet_wrap(
      ~dataset,
      nrow = 1,
      labeller = ggplot2::as_labeller(short_dataset_map)
    ) +
    ggplot2::scale_x_continuous(
      breaks = x_breaks,
      labels = x_labels,
      expand = ggplot2::expansion(add = 0.20)
    ) +
    ggplot2::scale_y_continuous(
      limits = y_limits,
      breaks = c(0, 0.25, 0.50, 0.75, 1.00),
      labels = c("0", "0.25", "0.50", "0.75", "1.00"),
      expand = ggplot2::expansion(mult = c(0.02, 0.03))
    ) +
    ggplot2::scale_fill_manual(
      values = variant_color_plot,
      breaks = variant_order_plot,
      labels = unname(variant_label_plot[variant_order_plot]),
      name = NULL,
      drop = FALSE
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(
          alpha = 0.85,
          shape = 21,
          colour = "black",
          size = 2.5
        )
      )
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Per-img F1 @ IoU 0.5"
    ) +
    ggplot2::theme(
      legend.position = "top",
      legend.direction = "horizontal",
      plot.margin = ggplot2::margin(
        t = 0,
        r = right_margin_pt,
        b = 0,
        l = 5.5,
        unit = "pt"
      )
    ) +
    theme_x30 +
    cowplot::panel_border(color = "grey60", size = 0.8)

  if (return_data) {
    return(
      list(
        plot = p,
        data = plot_metrics_tbl,
        method_order_plot = method_order_plot,
        variant_order_plot = variant_order_plot,
        x_base_map = x_base_map,
        variant_offsets = variant_offsets
      )
    )
  }

  p
}

f1_across_variants_upd <- make_f1_across_variants_readable_compressed(
  gen_comp_pw_full_img_met_df = gen_comp_pw_full_img_met_df,
  full_img_ns_met_df = full_img_ns_met_df,
  best_current_own_runs = best_current_own_runs,
  variants = variants,
  exclude_variants = c("no_scale"),
  method_order = method_order,
  dataset_order = dataset_order,
  method_label_map = method_label_map,
  variant_label_map = variant_label_map,
  variant_color_map = variant_color_map,
  short_dataset_map = short_dataset_map,
  method_color_map = method_color_map,
  human_x = 1.00,
  own_x = 1.50,
  first_generalist_x = 2.55,
  generalist_variant_spread = 0.44,
  jitter_width = 0.030
)




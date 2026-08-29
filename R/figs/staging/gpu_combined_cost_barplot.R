hspc_cost_summary <- dplyr::bind_rows(
  own_met_summary,
  met_summary_gen_swp
)


generalist_f1_df <- variant_metrics_tbl_scale |>
  dplyr::filter(
    variant %in% variants,
    method != "interhuman"
  ) |>
  dplyr::mutate(
    method = as.character(method),
    variant = as.character(variant),
    dataset = as.character(dataset),
    input_type = dplyr::case_when(
      variant == "full_img" ~ "full_img",
      variant %in% c("cht", "crop_by_cht") ~ "cht_crop",
      variant == "patchwise" ~ "patchwise",
      TRUE ~ variant
    )
  ) |>
  dplyr::group_by(method, dataset, input_type) |>
  dplyr::summarise(
    mean_f1 = mean(f1, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    dataset = factor(
      dataset,
      levels = c("keyence", "chem_screen", "combined")
    ),
    method_lab = dplyr::recode(
      method,
      !!!method_label_map,
      .default = method
    ),
    input_lab = dplyr::case_when(
      input_type == "full_img" ~ "Full-img",
      input_type == "cht_crop" ~ "CHT crop",
      input_type == "patchwise" ~ "CHT+Patch",
      TRUE ~ input_type
    ),
    input_type = factor(
      input_type,
      levels = c("full_img", "cht_crop", "patchwise")
    ),
    f1_lab = scales::number(mean_f1, accuracy = 0.01)
  )


make_generalist_relative_cost_f1_bar_vertical <- function(
    f1_df,
    hspc_summary_df,
    cht_seg_training_rt_df,
    variants,
    method_order,
    dataset_order = c("keyence", "chem_screen", "combined"),
    method_label_map,
    variant_color_map,
    short_dataset_map,
    exclude_variants = "no_scale",
    method_group_gap = 0.25,
    y_scale = c(
      "linear",
      "log_axis",
      "log10_value",
      "absolute_log10_value",
      "log10"
    ),
    rel_breaks = c(0.1, 1, 5, 10, 50, 100, 500),
    bar_dodge_width = 0.75,
    bar_width = 0.65,
    f1_text_size = 2,
    dataset_strip_size = 12,
    axis_text_size = 7.5,
    legend_text_size = 7.5,
    show_f1_text = TRUE,
    return_data = FALSE
) {

  y_scale <- match.arg(y_scale)

  if (y_scale == "log10") {
    y_scale <- "log_axis"
  }

  absolute_plot <- y_scale == "absolute_log10_value"

  pick_color <- function(keys, default) {
    for (key in keys) {
      if (
        key %in% names(variant_color_map) &&
        !is.na(variant_color_map[[key]])
      ) {
        return(unname(variant_color_map[[key]]))
      }
    }

    default
  }

  input_order <- c(
    "full_img",
    "cht_crop",
    "patchwise"
  )

  input_label_map <- c(
    own_method = "U-Net pipeline",
    full_img   = "Full-img",
    cht_crop   = "CHT crop",
    patchwise  = "CHT+Patch"
  )

  input_color_map <- c(
    own_method = pick_color(
      "own_method",
      "#CC79A7"
    ),
    full_img = pick_color(
      "full_img",
      "#D95F02"
    ),
    cht_crop = pick_color(
      c("cht", "crop_by_cht"),
      "#7570B3"
    ),
    patchwise = pick_color(
      "patchwise",
      "#E7298A"
    )
  )

  method_label_map_plot <- method_label_map
  method_label_map_plot["own_method"] <- "U-Net pipeline"

  variants_plot <- setdiff(
    variants,
    exclude_variants
  )

  cht_rt_summary <- cht_seg_training_rt_df |>
    dplyr::filter(
      method == "u_net",
      !is.na(epoch_seconds),
      !is.na(gpu_vram_peak_gb)
    ) |>
    dplyr::mutate(
      dataset = as.character(dataset),
      variant = as.character(variant)
    ) |>
    dplyr::group_by(dataset, variant) |>
    dplyr::summarise(
      gpu_gb_hours = sum(
        gpu_vram_peak_gb * epoch_seconds,
        na.rm = TRUE
      ) / 3600,
      .groups = "drop"
    )

  cht_required_df <- tibble::tribble(
    ~dataset,      ~source_dataset, ~source_variant,
    "keyence",     "keyence",       "cht_seg",
    "chem_screen", "chem_screen",   "cht_seg",
    "chem_screen", "chem_screen",   "cht_seg_large",
    "combined",    "keyence",       "cht_seg",
    "combined",    "chem_screen",   "cht_seg",
    "combined",    "chem_screen",   "cht_seg_large"
  ) |>
    dplyr::left_join(
      cht_rt_summary,
      by = c(
        "source_dataset" = "dataset",
        "source_variant" = "variant"
      )
    ) |>
    dplyr::mutate(
      gpu_gb_hours = tidyr::replace_na(
        gpu_gb_hours,
        0
      )
    )

  cht_total_df <- cht_required_df |>
    dplyr::group_by(dataset) |>
    dplyr::summarise(
      cht_setup_gpu_gb_hours = sum(
        gpu_gb_hours,
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  unet_baseline_df <- hspc_summary_df |>
    dplyr::filter(
      method == "own_method",
      !is.na(dataset),
      !is.na(gpu_gb_hours)
    ) |>
    dplyr::mutate(
      dataset = as.character(dataset)
    ) |>
    dplyr::group_by(dataset) |>
    dplyr::summarise(
      unet_hspc_gpu_gb_hours = sum(
        gpu_gb_hours,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      cht_total_df,
      by = "dataset"
    ) |>
    dplyr::mutate(
      cht_setup_gpu_gb_hours = tidyr::replace_na(
        cht_setup_gpu_gb_hours,
        0
      ),
      unet_pipeline_gpu_gb_hours =
        unet_hspc_gpu_gb_hours +
        cht_setup_gpu_gb_hours
    )

  missing_baseline <- setdiff(
    dataset_order,
    unet_baseline_df$dataset
  )

  if (length(missing_baseline) > 0) {
    stop(
      "Missing U-Net cost for dataset(s): ",
      paste(missing_baseline, collapse = ", ")
    )
  }

  generalist_cost_df <- hspc_summary_df |>
    dplyr::filter(
      !method %in% c("interhuman", "own_method"),
      !is.na(method),
      !is.na(dataset),
      !is.na(variant),
      !is.na(gpu_gb_hours)
    ) |>
    dplyr::mutate(
      method = as.character(method),
      dataset = as.character(dataset),
      variant = as.character(variant),
      input_type = dplyr::case_when(
        variant == "full_img" ~ "full_img",
        variant %in% c("cht", "crop_by_cht") ~ "cht_crop",
        variant == "patchwise" ~ "patchwise",
        TRUE ~ variant
      )
    ) |>
    dplyr::filter(
      variant %in% variants_plot,
      input_type %in% input_order
    ) |>
    dplyr::group_by(
      method,
      dataset,
      input_type
    ) |>
    dplyr::summarise(
      hspc_gpu_gb_hours = sum(
        gpu_gb_hours,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      cht_total_df,
      by = "dataset"
    ) |>
    dplyr::mutate(
      cht_setup_gpu_gb_hours = tidyr::replace_na(
        cht_setup_gpu_gb_hours,
        0
      ),
      uses_cht_setup = input_type %in%
        c("cht_crop", "patchwise"),
      workflow_gpu_gb_hours =
        hspc_gpu_gb_hours +
        dplyr::if_else(
          uses_cht_setup,
          cht_setup_gpu_gb_hours,
          0
        )
    ) |>
    dplyr::left_join(
      unet_baseline_df |>
        dplyr::select(
          dataset,
          unet_pipeline_gpu_gb_hours
        ),
      by = "dataset"
    ) |>
    dplyr::mutate(
      relative_cost =
        workflow_gpu_gb_hours /
        unet_pipeline_gpu_gb_hours
    ) |>
    dplyr::filter(
      is.finite(relative_cost),
      relative_cost > 0
    )

  cost_plot_df <- generalist_cost_df

  if (absolute_plot) {
    unet_cost_df <- unet_baseline_df |>
      dplyr::transmute(
        method = "own_method",
        dataset = dataset,
        input_type = "own_method",
        hspc_gpu_gb_hours =
          unet_hspc_gpu_gb_hours,
        cht_setup_gpu_gb_hours =
          cht_setup_gpu_gb_hours,
        uses_cht_setup = TRUE,
        workflow_gpu_gb_hours =
          unet_pipeline_gpu_gb_hours,
        unet_pipeline_gpu_gb_hours =
          unet_pipeline_gpu_gb_hours,
        relative_cost = 1
      )

    cost_plot_df <- dplyr::bind_rows(
      unet_cost_df,
      generalist_cost_df
    )
  }

  f1_clean_df <- f1_df |>
    dplyr::transmute(
      method = as.character(method),
      dataset = as.character(dataset),
      input_type = as.character(input_type),
      mean_f1 = as.numeric(mean_f1)
    ) |>
    dplyr::filter(
      input_type %in% input_order
    )

  methods_present <- unique(
    cost_plot_df$method
  )

  ordered_generalists <- intersect(
    setdiff(
      method_order,
      c("interhuman", "own_method")
    ),
    methods_present
  )

  ordered_generalists <- c(
    ordered_generalists,
    setdiff(
      methods_present,
      c("own_method", ordered_generalists)
    )
  )

  method_order_plot <- if (absolute_plot) {
    c("own_method", ordered_generalists)
  } else {
    ordered_generalists
  }

  method_label_levels <- dplyr::recode(
    method_order_plot,
    !!!method_label_map_plot,
    .default = method_order_plot
  )

  input_order_plot <- if (absolute_plot) {
    c("own_method", input_order)
  } else {
    input_order
  }

  plot_df <- cost_plot_df |>
    dplyr::left_join(
      f1_clean_df,
      by = c(
        "method",
        "dataset",
        "input_type"
      )
    ) |>
    dplyr::mutate(
      method_lab = dplyr::recode(
        method,
        !!!method_label_map_plot,
        .default = method
      ),
      dataset = factor(
        dataset,
        levels = dataset_order
      ),
      method = factor(
        method,
        levels = method_order_plot
      ),
      method_lab = factor(
        method_lab,
        levels = method_label_levels
      ),
      input_type = factor(
        input_type,
        levels = input_order_plot
      ),
      f1_lab = dplyr::if_else(
        is.na(mean_f1),
        "",
        scales::number(
          mean_f1,
          accuracy = 0.01
        )
      )
    )

  if (y_scale == "absolute_log10_value") {
    plot_df <- plot_df |>
      dplyr::filter(
        is.finite(workflow_gpu_gb_hours),
        workflow_gpu_gb_hours > 0
      ) |>
      dplyr::mutate(
        plot_y = log10(
          workflow_gpu_gb_hours
        )
      )

    baseline_y <- NA_real_

    y_axis_lab <- expression(
      "Training resource use " *
        "(" * log[10] * "(GPU-GB-hours))"
    )
  } else if (y_scale == "log10_value") {
    plot_df <- plot_df |>
      dplyr::mutate(
        plot_y = log10(relative_cost)
      )

    baseline_y <- 0

    y_axis_lab <- expression(
      log[10] *
        "(training cost relative to U-Net pipeline)"
    )
  } else if (y_scale == "log_axis") {
    plot_df <- plot_df |>
      dplyr::mutate(
        plot_y = relative_cost,
        f1_label_y = relative_cost * 1.15,
        f1_vjust = 0
      )

    positive_breaks <- rel_breaks[
      is.finite(rel_breaks) &
        rel_breaks > 0
    ]

    y_scale_layer <- ggplot2::scale_y_log10(
      breaks = positive_breaks,
      minor_breaks = NULL,
      labels = function(x) {
        paste0(
          scales::number(
            x,
            accuracy = 0.1,
            trim = TRUE
          ),
          "\u00d7"
        )
      },
      expand = ggplot2::expansion(
        mult = c(0.03, 0.12)
      )
    )

    baseline_y <- 1

    y_axis_lab <-
      "Training cost relative to\nU-Net pipeline (log scale)"
  } else {
    plot_df <- plot_df |>
      dplyr::mutate(
        plot_y = relative_cost
      )

    baseline_y <- 1

    y_axis_lab <-
      "Training cost relative\nto U-Net pipeline"
  }

  if (
    y_scale %in%
    c("absolute_log10_value", "log10_value")
  ) {

    y_range <- range(
      plot_df$plot_y,
      na.rm = TRUE
    )

    y_pad <- diff(y_range) * 0.035

    if (!is.finite(y_pad) || y_pad == 0) {
      y_pad <- 0.08
    }

    plot_df <- plot_df |>
      dplyr::mutate(
        f1_label_y = dplyr::if_else(
          plot_y >= 0,
          plot_y + y_pad,
          plot_y - y_pad
        ),
        f1_vjust = dplyr::if_else(
          plot_y >= 0,
          0,
          1
        )
      )

    if (y_scale == "absolute_log10_value") {

      major_breaks <- seq(
        min(
          0,
          floor(min(plot_df$plot_y, na.rm = TRUE))
        ),
        ceiling(max(plot_df$plot_y, na.rm = TRUE)),
        by = 1
      )

      minor_breaks <- seq(
        min(major_breaks),
        max(major_breaks),
        by = 0.5
      )

      y_scale_layer <- ggplot2::scale_y_continuous(
        breaks = major_breaks,
        minor_breaks = setdiff(
          minor_breaks,
          major_breaks
        ),
        labels = scales::label_number(
          accuracy = 1
        ),
        expand = ggplot2::expansion(
          mult = c(0, 0.08)
        )
      )

    } else {

      y_scale_layer <- ggplot2::scale_y_continuous(
        breaks = pretty(
          plot_df$plot_y,
          n = 6
        ),
        labels = scales::label_number(
          accuracy = 0.1
        ),
        expand = ggplot2::expansion(
          mult = c(0.08, 0.18)
        )
      )
    }
  }

  if (y_scale == "linear") {
    y_range <- range(
      plot_df$plot_y,
      na.rm = TRUE
    )

    y_pad <- diff(y_range) * 0.025

    if (!is.finite(y_pad) || y_pad == 0) {
      y_pad <- 0.08
    }

    plot_df <- plot_df |>
      dplyr::mutate(
        f1_label_y = dplyr::if_else(
          plot_y >= 1,
          plot_y + y_pad,
          plot_y - y_pad
        ),
        f1_vjust = dplyr::if_else(
          plot_y >= 1,
          0,
          1
        )
      )

    y_scale_layer <- ggplot2::scale_y_continuous(
      labels = function(x) {
        paste0(
          scales::number(
            x,
            accuracy = 1
          ),
          "\u00d7"
        )
      },
      expand = ggplot2::expansion(
        mult = c(0.03, 0.18)
      )
    )
  }

  if (absolute_plot) {

    bar_keys <- plot_df |>
      dplyr::distinct(
        method,
        method_lab,
        input_type
      ) |>
      dplyr::mutate(
        method_index = as.integer(method),
        input_index = as.integer(input_type)
      ) |>
      dplyr::arrange(
        method_index,
        input_index
      ) |>
      dplyr::group_by(method) |>
      dplyr::mutate(
        bar_index = dplyr::row_number(),
        n_bars = dplyr::n()
      ) |>
      dplyr::ungroup()

    axis_layout <- bar_keys |>
      dplyr::distinct(
        method,
        method_lab,
        method_index,
        n_bars
      ) |>
      dplyr::arrange(method_index) |>
      dplyr::mutate(
        group_width = n_bars * bar_width,

        group_start = cumsum(
          dplyr::lag(
            group_width + method_group_gap,
            default = 0
          )
        ),

        x_break = group_start + group_width / 2
      )

    bar_layout <- bar_keys |>
      dplyr::left_join(
        axis_layout |>
          dplyr::select(
            method,
            group_start
          ),
        by = "method"
      ) |>
      dplyr::mutate(
        x_pos =
          group_start +
          (bar_index - 0.5) * bar_width
      )

    plot_df <- plot_df |>
      dplyr::left_join(
        bar_layout |>
          dplyr::select(
            method,
            input_type,
            x_pos
          ),
        by = c(
          "method",
          "input_type"
        )
      )

    p <- ggplot2::ggplot(
      plot_df,
      ggplot2::aes(
        x = x_pos,
        y = plot_y,
        fill = input_type
      )
    ) +
      ggplot2::geom_col(
        width = bar_width,
        alpha = 0.9,
        color = "black",
        linewidth = 0.5
      ) +
      ggplot2::scale_x_continuous(
        breaks = axis_layout$x_break,
        labels = as.character(
          axis_layout$method_lab
        ),
        expand = ggplot2::expansion(
          add = bar_width * 0.6
        )
      )

    if (show_f1_text) {
      p <- p +
        ggplot2::geom_text(
          ggplot2::aes(
            y = f1_label_y,
            label = f1_lab,
            vjust = f1_vjust
          ),
          size = f1_text_size,
          color = "grey15",
          show.legend = FALSE
        )
    }

  } else {

    dodge <- ggplot2::position_dodge(
      width = bar_dodge_width
    )

    p <- ggplot2::ggplot(
      plot_df,
      ggplot2::aes(
        x = method_lab,
        y = plot_y,
        fill = input_type
      )
    ) +
      ggplot2::geom_col(
        position = dodge,
        width = bar_width,
        alpha = 0.9,
        color = "black",
        linewidth = 0.5
      )

    if (show_f1_text) {
      p <- p +
        ggplot2::geom_text(
          ggplot2::aes(
            y = f1_label_y,
            label = f1_lab,
            vjust = f1_vjust
          ),
          position = dodge,
          size = f1_text_size,
          color = "grey15",
          show.legend = FALSE
        )
    }
  }

  if (is.finite(baseline_y)) {
    p <- p +
      ggplot2::geom_hline(
        yintercept = baseline_y,
        linetype = "dashed",
        linewidth = 0.35,
        color = "grey45"
      )
  }

  p <- p +
    ggplot2::facet_grid(
      . ~ dataset,
      labeller = ggplot2::as_labeller(
        short_dataset_map
      )
    ) +
    y_scale_layer +
    ggplot2::scale_fill_manual(
      values = input_color_map,
      breaks = input_order_plot,
      labels = unname(
        input_label_map[input_order_plot]
      ),
      name = "Training configuration",
      drop = FALSE
    ) +
    ggplot2::labs(
      x = NULL,
      y = y_axis_lab
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(alpha = 1)
      )
    ) +
    ggplot2::coord_cartesian(
      clip = "off"
    ) +
    ggplot2::theme(
      legend.position = "top",
      legend.direction = "horizontal",
      legend.title = ggplot2::element_text(
        size = legend_text_size,
        face = "bold"
      ),
      legend.text = ggplot2::element_text(
        size = legend_text_size
      ),
      legend.key.size = grid::unit(
        8,
        "pt"
      ),
      legend.spacing.x = grid::unit(
        5,
        "pt"
      ),
      axis.text.x = ggplot2::element_text(
        size = axis_text_size,
        angle = 25,
        hjust = 1
      ),
      axis.text.y = ggplot2::element_text(
        size = axis_text_size - 0.5
      ),
      axis.title.y = ggplot2::element_text(
        size = axis_text_size + 0.5
      ),
      strip.text.x = ggplot2::element_text(
        size = dataset_strip_size,
        face = "bold",
        margin = ggplot2::margin(b = 4)
      ),
      panel.spacing.x = grid::unit(
        5,
        "pt"
      ),
      plot.margin = ggplot2::margin(
        t = 0,
        r = 14,
        b = 2,
        l = 4,
        unit = "pt"
      )
    ) +
    theme_x30 +
    cowplot::panel_border(
      color = "grey60",
      size = 0.8
    )

  if (return_data) {
    return(
      list(
        plot = p,
        plot_df = plot_df,
        generalist_cost_df = generalist_cost_df,
        unet_baseline_df = unet_baseline_df,
        cht_required_df = cht_required_df,
        cht_total_df = cht_total_df
      )
    )
  }

  p
}

generalist_relative_cost_bar_log10_value_obj <-
  make_generalist_relative_cost_f1_bar_vertical(
    f1_df = generalist_f1_df,
    show_f1_text = FALSE,
    hspc_summary_df = hspc_cost_summary,
    cht_seg_training_rt_df = cht_seg_training_rt_df,
    variants = variants,
    method_order = method_order,
    dataset_order = c("keyence", "combined", "chem_screen"),
    method_label_map = method_label_map,
    variant_color_map = variant_color_map,
    short_dataset_map = short_dataset_map,
    exclude_variants = c("no_scale"),
    y_scale = "log10_value",
    rel_breaks = c(0.1, 1, 10, 50, 100, 500),
    return_data = TRUE
  )

all_methods_absolute_log10_cost_obj <-
  make_generalist_relative_cost_f1_bar_vertical(
    f1_df = generalist_f1_df,
    hspc_summary_df = hspc_cost_summary,
    cht_seg_training_rt_df = cht_seg_training_rt_df,
    variants = variants,
    method_order = method_order,
    dataset_order = c(
      "keyence",
      "combined",
      "chem_screen"
    ),
    method_label_map = method_label_map,
    variant_color_map = variant_color_map,
    short_dataset_map = short_dataset_map,
    exclude_variants = "no_scale",
    y_scale = "absolute_log10_value",
    show_f1_text = FALSE,
    return_data = TRUE
  )

all_methods_absolute_log10_cost_obj$plot

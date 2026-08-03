source(file.path(getwd(), "R/figs/staging/gpu_cost_f1_scatter.R"))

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
    exclude_variants = c("no_scale"),

    # axis
    y_scale = c("linear", "log_axis", "log10_value", "log10"),
    rel_breaks = c(0.1, 1, 5, 10, 50, 100, 500),

    # visual controls
    bar_dodge_width = 0.75,
    bar_width = 0.65,
    f1_text_size = 2.0,
    dataset_strip_size = 12,
    axis_text_size = 7.5,
    legend_text_size = 7.5,
    show_f1_text = TRUE,
    return_data = FALSE
) {

  y_scale <- match.arg(y_scale)

  # Backward compatibility with your previous y_scale = "log10"
  if (y_scale == "log10") {
    y_scale <- "log_axis"
  }

  pick_named_color <- function(x, candidates, default = "grey50") {
    for (nm in candidates) {
      if (nm %in% names(x) && !is.na(x[[nm]])) {
        return(unname(x[[nm]]))
      }
    }
    default
  }

  variants_plot <- setdiff(variants, exclude_variants)

  input_order <- c("full_img", "cht_crop", "patchwise")

  input_label_map <- c(
    full_img = "Full-img",
    cht_crop = "CHT crop",
    patchwise = "CHT+Patch"
  )

  input_color_map <- c(
    full_img = pick_named_color(
      variant_color_map,
      "full_img",
      default = "#D95F02"
    ),
    cht_crop = pick_named_color(
      variant_color_map,
      c("cht", "crop_by_cht"),
      default = "#7570B3"
    ),
    patchwise = pick_named_color(
      variant_color_map,
      "patchwise",
      default = "#E7298A"
    )
  )

  # ============================================================
  # 1. CHT setup cost by dataset
  # ============================================================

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
      gpu_gb_seconds = sum(
        gpu_vram_peak_gb * epoch_seconds,
        na.rm = TRUE
      ),
      gpu_gb_hours = gpu_gb_seconds / 3600,
      .groups = "drop"
    )

  cht_required_df <- tibble::tribble(
    ~dataset,       ~source_dataset, ~source_variant, ~component,
    "keyence",      "keyence",       "cht_seg",       "Keyence CHT",
    "chem_screen",  "chem_screen",   "cht_seg",       "Chem Screen CHT",
    "chem_screen",  "chem_screen",   "cht_seg_large", "Chem Screen large CHT",
    "combined",     "keyence",       "cht_seg",       "Keyence CHT",
    "combined",     "chem_screen",   "cht_seg",       "Chem Screen CHT",
    "combined",     "chem_screen",   "cht_seg_large", "Chem Screen large CHT"
  ) |>
    dplyr::left_join(
      cht_rt_summary,
      by = c(
        "source_dataset" = "dataset",
        "source_variant" = "variant"
      )
    ) |>
    dplyr::mutate(
      gpu_gb_hours = tidyr::replace_na(gpu_gb_hours, 0)
    )

  cht_total_df <- cht_required_df |>
    dplyr::group_by(dataset) |>
    dplyr::summarise(
      cht_setup_gpu_gb_hours = sum(gpu_gb_hours, na.rm = TRUE),
      .groups = "drop"
    )

  # ============================================================
  # 2. U-Net pipeline baseline
  # denominator = U-Net HSPC training + required CHT setup
  # ============================================================

  unet_baseline_df <- hspc_summary_df |>
    dplyr::filter(
      method == "own_method",
      !is.na(gpu_gb_hours),
      !is.na(dataset)
    ) |>
    dplyr::mutate(
      dataset = as.character(dataset)
    ) |>
    dplyr::group_by(dataset) |>
    dplyr::summarise(
      unet_hspc_gpu_gb_hours = sum(gpu_gb_hours, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(cht_total_df, by = "dataset") |>
    dplyr::mutate(
      cht_setup_gpu_gb_hours = tidyr::replace_na(
        cht_setup_gpu_gb_hours,
        0
      ),
      unet_pipeline_gpu_gb_hours =
        unet_hspc_gpu_gb_hours + cht_setup_gpu_gb_hours
    )

  missing_baseline <- setdiff(dataset_order, unet_baseline_df$dataset)

  if (length(missing_baseline) > 0) {
    stop(
      "Missing own_method/U-Net baseline for dataset(s): ",
      paste(missing_baseline, collapse = ", ")
    )
  }

  # ============================================================
  # 3. Generalist workflow costs
  # Full-img = generalist training only
  # CHT crop / CHT+Patch = generalist training + CHT setup
  # ============================================================

  generalist_cost_df <- hspc_summary_df |>
    dplyr::filter(
      !method %in% c("interhuman", "own_method"),
      !is.na(gpu_gb_hours),
      !is.na(method),
      !is.na(variant),
      !is.na(dataset)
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
    dplyr::filter(
      variant %in% variants_plot,
      input_type %in% input_order
    ) |>
    dplyr::group_by(method, dataset, input_type) |>
    dplyr::summarise(
      hspc_gpu_gb_hours = sum(gpu_gb_hours, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(cht_total_df, by = "dataset") |>
    dplyr::mutate(
      cht_setup_gpu_gb_hours = tidyr::replace_na(
        cht_setup_gpu_gb_hours,
        0
      ),
      uses_cht_setup = input_type %in% c("cht_crop", "patchwise"),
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
        dplyr::select(dataset, unet_pipeline_gpu_gb_hours),
      by = "dataset"
    ) |>
    dplyr::mutate(
      relative_cost =
        workflow_gpu_gb_hours / unet_pipeline_gpu_gb_hours
    ) |>
    dplyr::filter(
      !is.na(relative_cost),
      relative_cost > 0
    )

  # ============================================================
  # 4. Clean F1 dataframe and join
  # ============================================================

  f1_clean_df <- f1_df |>
    dplyr::mutate(
      method = as.character(method),
      dataset = as.character(dataset),
      input_type = as.character(input_type),
      mean_f1 = as.numeric(mean_f1),
      method_lab = as.character(method_lab),
      input_lab = as.character(input_lab),
      f1_lab = dplyr::if_else(
        is.na(f1_lab) | f1_lab == "",
        scales::number(mean_f1, accuracy = 0.01),
        as.character(f1_lab)
      )
    ) |>
    dplyr::filter(input_type %in% input_order)

  plot_df <- generalist_cost_df |>
    dplyr::left_join(
      f1_clean_df |>
        dplyr::select(
          method,
          dataset,
          input_type,
          mean_f1,
          method_lab,
          input_lab,
          f1_lab
        ),
      by = c("method", "dataset", "input_type")
    ) |>
    dplyr::mutate(
      method_lab = dplyr::if_else(
        is.na(method_lab) | method_lab == "",
        dplyr::recode(
          method,
          !!!method_label_map,
          .default = method
        ),
        method_lab
      ),
      input_lab = dplyr::if_else(
        is.na(input_lab) | input_lab == "",
        dplyr::recode(
          input_type,
          !!!input_label_map,
          .default = input_type
        ),
        input_lab
      ),
      f1_lab = dplyr::if_else(
        is.na(f1_lab) | f1_lab == "",
        "",
        f1_lab
      )
    )

  # ============================================================
  # 5. Factor order for model x-axis
  # ============================================================

  generalist_methods_present <- unique(plot_df$method)

  method_order_plot <- intersect(
    setdiff(method_order, c("interhuman", "own_method")),
    generalist_methods_present
  )

  method_order_plot <- c(
    method_order_plot,
    setdiff(generalist_methods_present, method_order_plot)
  )

  method_x_tbl <- tibble::tibble(
    method = method_order_plot,
    method_lab_axis = dplyr::recode(
      method,
      !!!method_label_map,
      .default = method
    )
  )

  plot_df <- plot_df |>
    dplyr::mutate(
      dataset = factor(dataset, levels = dataset_order),
      method = factor(method, levels = method_order_plot),
      input_type = factor(input_type, levels = input_order)
    ) |>
    dplyr::left_join(method_x_tbl, by = "method") |>
    dplyr::mutate(
      method_lab = dplyr::if_else(
        is.na(method_lab) | method_lab == "",
        as.character(method_lab_axis),
        as.character(method_lab)
      ),
      method_lab = factor(
        method_lab,
        levels = method_x_tbl$method_lab_axis
      ),
      f1_short_lab = dplyr::if_else(
        is.na(mean_f1),
        "",
        scales::number(mean_f1, accuracy = 0.01)
      )
    )

  # ============================================================
  # 6. Shared y-axis scale
  # ============================================================

  rel_breaks_pos <- rel_breaks[
    is.finite(rel_breaks) & rel_breaks > 0
  ]

  if (length(rel_breaks_pos) == 0) {
    stop("rel_breaks must contain at least one positive finite value.")
  }

  rel_break_labels <- function(x) {
    paste0(scales::number(x, accuracy = NULL, trim = TRUE), "\u00d7")
  }

  if (y_scale == "log_axis") {

    # Option 1: true ggplot log-scale axis.
    # Data remain relative costs: 1 = U-Net baseline.
    plot_df <- plot_df |>
      dplyr::mutate(
        plot_y = relative_cost,
        f1_label_y = relative_cost * 1.15,
        f1_vjust = 0
      )

    y_scale_layer <- ggplot2::scale_y_log10(
      breaks = rel_breaks_pos,
      minor_breaks = NULL,
      labels = function(x) {
        paste0(scales::number(x, accuracy = 0.1, trim = TRUE), "\u00d7")
      },
      limits = c(
        min(rel_breaks_pos),
        max(max(plot_df$relative_cost, na.rm = TRUE) * 1.15, max(rel_breaks_pos))
      ),
      expand = ggplot2::expansion(mult = c(0.02, 0.08)),
      guide = ggplot2::guide_axis(check.overlap = FALSE)
    )

    baseline_y <- 1

    y_axis_lab <- "Training cost relative\nto U-Net pipeline (log scale)"

  } else if (y_scale == "log10_value") {

    # Option 2: plot actual log10(relative cost).
    # Baseline is 0 because log10(1) = 0.
    plot_df <- plot_df |>
      dplyr::mutate(
        log10_relative_cost = log10(relative_cost),
        plot_y = log10_relative_cost
      )

    y_range <- range(plot_df$plot_y, na.rm = TRUE)
    y_pad <- diff(y_range) * 0.035

    if (is.na(y_pad) || y_pad == 0) {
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

    y_scale_layer <- ggplot2::scale_y_continuous(
      breaks = log10(rel_breaks_pos),
      labels = function(x) {
        scales::number(x, accuracy = 0.1, trim = TRUE)
      },
      expand = ggplot2::expansion(mult = c(0.08, 0.25))
    )

    baseline_y <- 0

    y_axis_lab <- expression(log[10]~"(training cost relative to U-Net pipeline)")

    baseline_y <- 0

    y_axis_lab <- "log10 training cost\nrelative to U-Net pipeline"

  } else {

    # Option 3: linear axis.
    y_range <- range(plot_df$relative_cost, na.rm = TRUE)
    y_pad <- diff(y_range) * 0.025

    if (is.na(y_pad) || y_pad == 0) {
      y_pad <- max(plot_df$relative_cost, na.rm = TRUE) * 0.025
    }

    plot_df <- plot_df |>
      dplyr::mutate(
        plot_y = relative_cost,
        f1_label_y = dplyr::if_else(
          relative_cost >= 1,
          relative_cost + y_pad,
          relative_cost - y_pad
        ),
        f1_vjust = dplyr::if_else(
          relative_cost >= 1,
          0,
          1
        )
      )

    y_scale_layer <- ggplot2::scale_y_continuous(
      labels = function(x) {
        paste0(scales::number(x, accuracy = 1), "\u00d7")
      },
      expand = ggplot2::expansion(mult = c(0.02, 0.18))
    )

    baseline_y <- 1

    y_axis_lab <- "Training cost relative\nto U-Net pipeline"
  }

  # ============================================================
  # 7. Plot
  # ============================================================

  p <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = method_lab,
      y = plot_y,
      fill = input_type
    )
  ) +
    ggplot2::geom_hline(
      yintercept = baseline_y,
      linetype = "dashed",
      linewidth = 0.35,
      color = "grey45"
    ) +
    ggplot2::geom_col(
      position = ggplot2::position_dodge(width = bar_dodge_width),
      width = bar_width,
      alpha = 0.90,
      color = "black",
      linewidth = 0.5
    )

  if (show_f1_text) {
    p <- p +
      ggplot2::geom_text(
        ggplot2::aes(
          y = f1_label_y,
          label = f1_short_lab,
          vjust = f1_vjust
        ),
        position = ggplot2::position_dodge(width = bar_dodge_width),
        size = f1_text_size,
        color = "grey15",
        show.legend = FALSE
      )
  }

  p <- p +
    ggplot2::facet_grid(
      . ~ dataset,
      labeller = ggplot2::as_labeller(short_dataset_map)
    ) +
    y_scale_layer +
    ggplot2::scale_fill_manual(
      values = input_color_map,
      breaks = input_order,
      labels = unname(input_label_map[input_order]),
      name = "Input representation",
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
    ggplot2::coord_cartesian(clip = "off")

  if (show_f1_text) {
    note_df <- tibble::tibble(
      dataset = factor(
        tail(dataset_order, 1),
        levels = dataset_order
      ),
      method_lab = factor(
        tail(method_x_tbl$method_lab_axis, 1),
        levels = method_x_tbl$method_lab_axis
      ),
      note_lab = "Numbers above bars indicate F1@0.5 IoU"
    )

    p <- p +
      ggplot2::geom_text(
        data = note_df,
        ggplot2::aes(
          x = method_lab,
          y = Inf,
          label = note_lab
        ),
        inherit.aes = FALSE,
        hjust = 0.8,
        vjust = 1.3,
        size = axis_text_size / 3,
        color = "grey25"
      )
  }

  p <- p +
    ggplot2::theme(
      legend.position = "top",
      legend.direction = "horizontal",
      legend.title = ggplot2::element_text(
        size = legend_text_size,
        face = "bold"
      ),
      legend.text = ggplot2::element_text(size = legend_text_size),
      legend.key.size = grid::unit(8, "pt"),
      legend.spacing.x = grid::unit(5, "pt"),

      axis.text.x = ggplot2::element_text(
        size = axis_text_size,
        angle = 25,
        hjust = 1
      ),
      axis.text.y = ggplot2::element_text(size = axis_text_size - 0.5),
      axis.title.y = ggplot2::element_text(size = axis_text_size + 0.5),

      strip.text.x = ggplot2::element_text(
        size = dataset_strip_size,
        face = "bold",
        margin = ggplot2::margin(b = 4)
      ),

      panel.spacing.x = grid::unit(5, "pt"),
      plot.margin = ggplot2::margin(
        t = 0,
        r = 14,
        b = 2,
        l = 4,
        unit = "pt"
      )
    ) +
    theme_x30 +
    cowplot::panel_border(color = "grey60", size = 0.8)

  if (return_data) {
    return(
      list(
        plot = p,
        plot_df = plot_df,
        generalist_cost_df = generalist_cost_df,
        f1_clean_df = f1_clean_df,
        cht_required_df = cht_required_df,
        cht_total_df = cht_total_df,
        unet_baseline_df = unet_baseline_df,
        input_color_map = input_color_map,
        method_x_tbl = method_x_tbl,
        y_scale = y_scale
      )
    )
  }

  p
}

generalist_relative_cost_bar_log_axis_obj <-
  make_generalist_relative_cost_f1_bar_vertical(
    f1_df = generalist_f1_df,
    hspc_summary_df = hspc_cost_summary,
    show_f1_text = FALSE,
    cht_seg_training_rt_df = cht_seg_training_rt_df,
    variants = variants,
    method_order = method_order,
    dataset_order = c("keyence", "combined", "chem_screen"),
    method_label_map = method_label_map,
    variant_color_map = variant_color_map,
    short_dataset_map = short_dataset_map,
    exclude_variants = c("no_scale"),
    y_scale = "log_axis",
    rel_breaks = c(0.5, 1, 2, 10, 50, 100, 500),
    return_data = TRUE
  )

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

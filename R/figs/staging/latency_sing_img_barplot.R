make_latency_f1_workflow_bar_from_obj <- function(
    latency_f1_obj,
    variant_color_map = NULL,
    short_dataset_map,

    # y-axis
    latency_unit = c("s", "ms"),
    y_scale = c("log_axis", "linear"),
    y_breaks = NULL,
    y_limits = NULL,
    force_y_break_limits = TRUE,

    # F1 labels
    show_f1_text = TRUE,
    f1_col = c("mean_f1", "median_f1"),

    # visual controls
    bar_dodge_width = 0.75,
    bar_width = 0.65,
    f1_text_size = 2.0,
    dataset_strip_size = 12,
    axis_text_size = 7.5,
    legend_text_size = 7.5,
    return_data = FALSE
) {

  latency_unit <- match.arg(latency_unit)
  y_scale <- match.arg(y_scale)
  f1_col <- match.arg(f1_col)

  if (!is.list(latency_f1_obj) ||
      !"workflow_summary_df" %in% names(latency_f1_obj)) {
    stop("latency_f1_obj must be the list returned by build_latency_f1_workflow_data().")
  }

  workflow_df <- latency_f1_obj$workflow_summary_df

  y_col <- dplyr::case_when(
    latency_unit == "s" ~ "workflow_latency_s",
    latency_unit == "ms" ~ "workflow_latency_ms"
  )

  required_cols <- c(
    "dataset_name",
    "method_lab",
    "input_type",
    "input_lab",
    y_col
  )

  if (show_f1_text) {
    required_cols <- c(required_cols, f1_col)
  }

  missing_cols <- setdiff(required_cols, names(workflow_df))

  if (length(missing_cols) > 0) {
    stop(
      "workflow_summary_df is missing required column(s): ",
      paste(missing_cols, collapse = ", ")
    )
  }

  input_order <- c("full_img", "cht_crop", "patchwise")

  input_label_map <- c(
    full_img = "Full-img",
    cht_crop = "CHT crop",
    patchwise = "CHT+Patch"
  )

  pick_named_color <- function(x, candidates, default = "grey50") {
    if (is.null(x)) {
      return(default)
    }

    for (nm in candidates) {
      if (nm %in% names(x) && !is.na(x[[nm]])) {
        return(unname(x[[nm]]))
      }
    }

    default
  }

  input_color_map <- c(
    full_img = pick_named_color(
      variant_color_map,
      "full_img",
      default = "#D95F02"
    ),
    cht_crop = pick_named_color(
      variant_color_map,
      c("cht", "crop_by_cht", "cht_crop"),
      default = "#7570B3"
    ),
    patchwise = pick_named_color(
      variant_color_map,
      c("patchwise", "cht_patch", "cht_patches"),
      default = "#E7298A"
    )
  )

  # ------------------------------------------------------------
  # Minimal plot-only cleanup.
  # No latency/F1 summarization happens here.
  # ------------------------------------------------------------

  plot_df <- workflow_df |>
    dplyr::mutate(
      plot_y = suppressWarnings(as.numeric(.data[[y_col]])),
      input_type = factor(
        as.character(input_type),
        levels = input_order
      ),
      input_lab = factor(
        as.character(input_lab),
        levels = unname(input_label_map[input_order])
      )
    ) |>
    dplyr::filter(
      !is.na(plot_y),
      plot_y > 0
    )

  if ("method_x_tbl" %in% names(latency_f1_obj) &&
      "method_lab_axis" %in% names(latency_f1_obj$method_x_tbl)) {

    method_lab_levels <- latency_f1_obj$method_x_tbl$method_lab_axis

    plot_df <- plot_df |>
      dplyr::mutate(
        method_lab = factor(
          as.character(method_lab),
          levels = method_lab_levels
        )
      )
  }

  if (show_f1_text) {
    plot_df <- plot_df |>
      dplyr::mutate(
        f1_value = suppressWarnings(as.numeric(.data[[f1_col]])),
        f1_short_lab = dplyr::if_else(
          is.na(f1_value),
          "",
          scales::number(f1_value, accuracy = 0.01)
        )
      )
  } else {
    plot_df <- plot_df |>
      dplyr::mutate(
        f1_short_lab = ""
      )
  }

  axis_number_labels <- function(x) {
    scales::number(x, accuracy = NULL, trim = TRUE)
  }

  unit_lab <- dplyr::case_when(
    latency_unit == "s" ~ "s",
    latency_unit == "ms" ~ "ms"
  )

  y_axis_lab <- dplyr::case_when(
    y_scale == "log_axis" ~ paste0(
      "Single-image workflow latency\n(",
      unit_lab,
      ", log scale)"
    ),
    TRUE ~ paste0(
      "Single-image workflow latency\n(",
      unit_lab,
      ")"
    )
  )

  # ------------------------------------------------------------
  # Y scale and F1 label positions
  # ------------------------------------------------------------

  if (y_scale == "log_axis") {

    if (is.null(y_breaks)) {
      y_breaks_pos <- scales::breaks_log(n = 6)(
        range(plot_df$plot_y, na.rm = TRUE)
      )
    } else {
      y_breaks_pos <- y_breaks
    }

    y_breaks_pos <- sort(unique(y_breaks_pos[
      is.finite(y_breaks_pos) & y_breaks_pos > 0
    ]))

    if (length(y_breaks_pos) == 0) {
      stop("For log_axis, y_breaks must contain at least one positive finite value.")
    }

    if (is.null(y_limits)) {
      if (force_y_break_limits) {
        y_lower <- min(
          min(y_breaks_pos),
          min(plot_df$plot_y, na.rm = TRUE) * 0.90
        )

        y_upper <- max(
          max(y_breaks_pos),
          max(plot_df$plot_y, na.rm = TRUE) * 1.20
        )
      } else {
        y_lower <- min(plot_df$plot_y, na.rm = TRUE) * 0.90
        y_upper <- max(plot_df$plot_y, na.rm = TRUE) * 1.20
      }

      y_limits_use <- c(y_lower, y_upper)
    } else {
      y_limits_use <- y_limits
    }

    plot_df <- plot_df |>
      dplyr::mutate(
        f1_label_y = plot_y * 1.15,
        f1_vjust = 0
      )

    y_scale_layer <- ggplot2::scale_y_log10(
      breaks = y_breaks_pos,
      minor_breaks = NULL,
      labels = axis_number_labels,
      limits = y_limits_use,
      expand = ggplot2::expansion(mult = c(0.02, 0.08)),
      guide = ggplot2::guide_axis(check.overlap = FALSE)
    )

  } else {

    y_range <- range(plot_df$plot_y, na.rm = TRUE)
    y_pad <- diff(y_range) * 0.025

    if (is.na(y_pad) || y_pad == 0) {
      y_pad <- max(plot_df$plot_y, na.rm = TRUE) * 0.025
    }

    plot_df <- plot_df |>
      dplyr::mutate(
        f1_label_y = plot_y + y_pad,
        f1_vjust = 0
      )

    y_scale_layer <- ggplot2::scale_y_continuous(
      breaks = y_breaks,
      labels = axis_number_labels,
      limits = y_limits,
      expand = ggplot2::expansion(mult = c(0.02, 0.18))
    )
  }

  # ------------------------------------------------------------
  # Plot
  # ------------------------------------------------------------

  p <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = method_lab,
      y = plot_y,
      fill = input_type
    )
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
        data = plot_df |>
          dplyr::filter(f1_short_lab != ""),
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
      . ~ dataset_name,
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
      dataset_name = tail(unique(plot_df$dataset_name), 1),
      method_lab = tail(levels(plot_df$method_lab), 1),
      note_lab = "Numbers above bars indicate F1@0.5 IoU"
    ) |>
      dplyr::mutate(
        dataset_name = factor(
          dataset_name,
          levels = levels(plot_df$dataset_name)
        ),
        method_lab = factor(
          method_lab,
          levels = levels(plot_df$method_lab)
        )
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
    )

  if (exists("theme_x30", inherits = TRUE)) {
    p <- p + get("theme_x30", inherits = TRUE)
  }

  p <- p +
    cowplot::panel_border(color = "grey60", size = 0.8)

  if (return_data) {
    return(
      list(
        plot = p,
        plot_df = plot_df,
        y_scale = y_scale,
        latency_unit = latency_unit,
        y_breaks = if (exists("y_breaks_pos")) y_breaks_pos else y_breaks,
        show_f1_text = show_f1_text
      )
    )
  }

  p
}


single_image_latency_bar_obj <-
  make_latency_f1_workflow_bar_from_obj(
    latency_f1_obj = latency_f1_obj,
    variant_color_map = variant_color_map,
    short_dataset_map = short_dataset_map,

    latency_unit = "s",
    y_scale = "log_axis",
    y_breaks = c(0.1, 0.2, 1, 5, 10, 50, 100, 500),
    force_y_break_limits = TRUE,

    show_f1_text = FALSE,
    return_data = TRUE
  )

single_image_latency_bar_plot <-
  single_image_latency_bar_obj$plot

single_image_latency_bar_plot

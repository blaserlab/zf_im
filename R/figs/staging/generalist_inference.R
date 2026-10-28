

# inf_dataset_map / inf_dataset_order are also used by generalist_inf_best.R
# and sup_generalist_inf.R, so they are defined once in R/globals.R.

main <- function() {
  scale_palette_name <- "Dark2"
  metric_x_limits <- c(0, 0.8)

  interhuman_vals <- full_img_ns_met_df |>
    dplyr::filter(method == "interhuman") |>
    dplyr::group_by(dataset) |>
    dplyr::summarise(
      interhuman_f1 = mean(f1, na.rm = TRUE),
      .groups = "drop"
    )

  get_rel_scale_colors <- function(x, palette_name = "Dark2") {
    levs <- sort(unique(as.character(x)), na.last = TRUE)
    levs <- levs[!is.na(levs)]

    n <- length(levs)

    if (n == 0) {
      return(character(0))
    }

    base_cols <- RColorBrewer::brewer.pal(
      n = max(3, min(8, n)),
      name = palette_name
    )

    cols <- if (n <= length(base_cols)) {
      base_cols[seq_len(n)]
    } else {
      grDevices::colorRampPalette(base_cols)(n)
    }

    stats::setNames(cols, levs)
  }

  # stardist_summary / cellpose_sam_summary / ms_summary (and the underlying
  # stardist_res / cellpose_sam_res / ms_sam_res, plus the
  # summarise_and_get_best_run_df() helper that builds them) are also used by
  # sup_generalist_inf.R, so they are defined once in R/globals.R.

  plot_generalist_inf_allpoints_star_best <- function(
      stardist_summary,
      cellpose_summary,
      microsam_summary,
      dataset_map,
      dataset_order = names(dataset_map),
      y_limits = c(0, 0.85),
      palette_name = "Dark2",
      interhuman_df = NULL,
      jitter_width = 0.14,
      interhuman_label_offset = 0.025,
      show_best_star = TRUE
  ) {

    scale_levels <- c(
      "Native",
      "0.25×",
      "0.50×",
      "0.75×",
      "1.0×",
      "1.5×"
    )

    rescaled_levels <- setdiff(scale_levels, "Native")

    rescaled_cols <- RColorBrewer::brewer.pal(
      n = max(3, length(rescaled_levels)),
      name = palette_name
    )[seq_along(rescaled_levels)]

    fill_vals <- c(
      "Native" = "#BDBDBD",
      stats::setNames(rescaled_cols, rescaled_levels)
    )

    names(fill_vals) <- scale_levels

    method_levels <- c(
      "Cellpose-SAM",
      "microSAM",
      "StarDist-fluo",
      "StarDist-dsb2018"
    )

    combined_summary <- dplyr::bind_rows(
      stardist_summary |>
        dplyr::mutate(
          method_family = dplyr::case_when(
            pretrained_model == "2D_versatile_fluo" ~ "StarDist-fluo",
            pretrained_model == "2D_paper_dsb2018" ~ "StarDist-dsb2018",
            TRUE ~ as.character(pretrained_model)
          )
        ),

      cellpose_summary |>
        dplyr::mutate(
          method_family = "Cellpose-SAM"
        ),

      microsam_summary |>
        dplyr::mutate(
          method_family = "microSAM"
        )
    ) |>
      dplyr::filter(dataset %in% dataset_order) |>
      dplyr::mutate(
        dataset = factor(dataset, levels = dataset_order),
        method_family = factor(method_family, levels = method_levels),

        rel_scale_label = dplyr::case_when(
          is.na(rel_scale) ~ "Native",
          as.character(rel_scale) %in% c("0.25") ~ "0.25×",
          as.character(rel_scale) %in% c("0.5", "0.50") ~ "0.50×",
          as.character(rel_scale) %in% c("0.75") ~ "0.75×",
          as.character(rel_scale) %in% c("1", "1.0") ~ "1.0×",
          as.character(rel_scale) %in% c("1.5", "1.50") ~ "1.5×",
          TRUE ~ as.character(rel_scale)
        ),

        rel_scale_label = factor(
          rel_scale_label,
          levels = scale_levels
        )
      )

    best_pts <- combined_summary |>
      dplyr::filter(method_family != "StarDist-dsb2018") |>
      dplyr::group_by(dataset, method_family) |>
      dplyr::slice_max(
        order_by = mean_f1,
        n = 1,
        with_ties = FALSE
      ) |>
      dplyr::ungroup()

    p <- ggplot2::ggplot(
      combined_summary,
      ggplot2::aes(
        x = method_family,
        y = mean_f1,
        fill = rel_scale_label
      )
    ) +
      ggplot2::geom_point(
        shape = 21,
        colour = "grey20",
        stroke = 0.25,
        alpha = 0.50,
        size = 1.5,
        position = ggplot2::position_jitter(
          width = jitter_width,
          height = 0,
          seed = 1
        ),
        show.legend = TRUE
      )

    if (!is.null(interhuman_df)) {
      interhuman_plot_df <- interhuman_df |>
        dplyr::filter(dataset %in% dataset_order) |>
        dplyr::mutate(
          dataset = factor(dataset, levels = dataset_order),
          method_family = factor("StarDist-dsb2018", levels = method_levels),
          interhuman_label_y = interhuman_f1 - interhuman_label_offset,
          interhuman_label = "Inter-human agreement"
        )

      p <- p +
        ggplot2::geom_hline(
          data = interhuman_plot_df,
          ggplot2::aes(yintercept = interhuman_f1),
          inherit.aes = FALSE,
          linetype = "dashed",
          linewidth = 0.35,
          colour = "grey35"
        ) +
        ggplot2::geom_text(
          data = interhuman_plot_df,
          ggplot2::aes(
            x = method_family,
            y = interhuman_label_y,
            label = interhuman_label
          ),
          inherit.aes = FALSE,
          hjust = 1.0,
          vjust = 1.0,
          size = 2.1,
          colour = "grey35"
        )
    }

    p <- p +
      ggplot2::facet_wrap(
        ~dataset,
        nrow = 1,
        labeller = ggplot2::as_labeller(dataset_map)
      ) +
      ggplot2::scale_y_continuous(
        breaks = c(0.25, 0.50, 0.75),
        labels = c("0.25", "0.50", "0.75"),
        expand = ggplot2::expansion(mult = c(0.02, 0.04))
      ) +
      ggplot2::coord_cartesian(
        ylim = y_limits
      ) +
      ggplot2::scale_fill_manual(
        values = fill_vals,
        name = "Rescaling\nto goal diam.",
        drop = FALSE
      ) +
      ggplot2::labs(
        x = NULL,
        y = "Mean F1 Per Param Combo"
      ) +
      ggplot2::theme(
        legend.position = "right",
        legend.direction = "vertical",
        legend.box = "vertical"
      ) +
      theme_x30 +
      cowplot::panel_border()

    if (show_best_star) {
      p <- p +
        ggplot2::geom_point(
          data = best_pts,
          ggplot2::aes(
            x = method_family,
            y = mean_f1
          ),
          inherit.aes = FALSE,
          shape = 8,
          size = 5.3,
          colour = "white",
          show.legend = FALSE
        ) +
        ggplot2::geom_point(
          data = best_pts,
          ggplot2::aes(
            x = method_family,
            y = mean_f1,
            shape = "Best params"
          ),
          inherit.aes = FALSE,
          size = 4.0,
          colour = "black",
          show.legend = TRUE
        ) +
        ggplot2::scale_shape_manual(
          values = c("Best params" = 8),
          name = NULL
        ) +
        ggplot2::guides(
          fill = ggplot2::guide_legend(
            order = 1,
            ncol = 1,
            byrow = TRUE,
            override.aes = list(
              shape = 21,
              colour = "grey20",
              size = 2.8,
              alpha = 1
            )
          ),
          shape = ggplot2::guide_legend(
            order = 2,
            override.aes = list(
              shape = 8,
              size = 4.0,
              colour = "black",
              alpha = 1
            )
          )
        )
    } else {
      p <- p +
        ggplot2::guides(
          fill = ggplot2::guide_legend(
            order = 1,
            ncol = 1,
            byrow = TRUE,
            override.aes = list(
              shape = 21,
              colour = "grey20",
              size = 2.8,
              alpha = 1
            )
          )
        )
    }

    p
  }

  generalist_inf_allpoints <- plot_generalist_inf_allpoints_star_best(
    stardist_summary = stardist_summary,
    cellpose_summary = cellpose_sam_summary,
    microsam_summary = ms_summary,
    dataset_map = inf_dataset_map,
    dataset_order = inf_dataset_order,
    y_limits = c(0, 0.80),
    palette_name = scale_palette_name,
    interhuman_df = interhuman_vals,
    jitter_width = 0.14,
    show_best_star = FALSE
  )

  return(generalist_inf_allpoints)
}

generalist_inf_allpoints <- main()
generalist_inf_allpoints

rm(main)

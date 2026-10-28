main <- function() {
  make_f1_boxplot_multi_best_vertical <- function(
      model_list,
      short_dataset_map,
      source_order = NULL,
      highlight_median_method = "stardist",
      highlight_median = TRUE,
      median_color = "black",
      median_size = 3.8,
      median_stroke = 1,
      jitter_width = 0.12,
      box_width = 0.60,
      box_fill = NA,
      box_color = "black",
      box_alpha = 0.85,
      box_linewidth = 0.3,
      point_shape = 21,
      point_color = "black",
      point_fill = "grey85",
      point_alpha = 1,
      point_size = 1.8,
      right_margin_pt = 20,
      print_median_rows = TRUE
  ) {

    method_order <- c(
      "interhuman",
      "cellpose_sam",
      "micro_sam",
      "stardist"
    )

    method_labels <- c(
      interhuman = "Interhuman",
      cellpose_sam = "Cellpose-SAM",
      micro_sam = "microSAM",
      stardist = "StarDist-fluo"
    )

    ihm <- full_img_ns_met_df |>
      dplyr::filter(method == "interhuman") |>
      dplyr::mutate(
        method = "interhuman",
        plot_method = "interhuman",
        source = dataset
      )

    model_df <- purrr::imap_dfr(model_list, function(df, method_nm) {
      df |>
        dplyr::group_by(dataset, file) |>
        dplyr::summarise(
          tp = sum(tp, na.rm = TRUE),
          fp = sum(fp, na.rm = TRUE),
          fn = sum(fn, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          method = method_nm,
          plot_method = method_nm,
          source = dataset,
          precision = dplyr::if_else(tp + fp == 0, 0, tp / (tp + fp)),
          recall = dplyr::if_else(tp + fn == 0, 0, tp / (tp + fn)),
          f1 = dplyr::if_else(
            precision + recall == 0,
            0,
            2 * precision * recall / (precision + recall)
          )
        )
    })

    select_cols <- intersect(names(ihm), names(model_df))

    combined_df <- dplyr::bind_rows(
      ihm |> dplyr::select(dplyr::all_of(select_cols)),
      model_df |> dplyr::select(dplyr::all_of(select_cols))
    )

    if (!is.null(source_order)) {
      present_source_order <- intersect(source_order, unique(combined_df$source))

      combined_df <- combined_df |>
        dplyr::mutate(
          source = factor(source, levels = present_source_order),
          dataset = factor(dataset, levels = present_source_order)
        )
    }

    combined_df <- combined_df |>
      dplyr::mutate(
        plot_method = factor(plot_method, levels = method_order),
        method = factor(method, levels = method_order),
        is_human = plot_method == "interhuman"
      )

    model_plot_df <- combined_df |>
      dplyr::filter(!is_human)

    human_plot_df <- combined_df |>
      dplyr::filter(is_human)

    median_df <- combined_df |>
      dplyr::filter(plot_method == highlight_median_method) |>
      dplyr::group_by(source, plot_method) |>
      dplyr::mutate(
        median_f1 = stats::median(f1, na.rm = TRUE),
        median_dist = abs(f1 - median_f1)
      ) |>
      dplyr::slice_min(
        order_by = median_dist,
        n = 1,
        with_ties = FALSE
      ) |>
      dplyr::ungroup()

    if (print_median_rows) {
      print(
        median_df |>
          dplyr::select(dplyr::any_of(c(
            "source", "plot_method", "dataset", "file", "f1", "median_f1"
          )))
      )
    }

    ggplot() + ggplot2::geom_boxplot(
      data = combined_df,
      ggplot2::aes(
        x = plot_method,
        y = f1
      ),
      width = box_width,
      outlier.shape = NA,
      fill = box_fill,
      colour = box_color,
      alpha = box_alpha,
      linewidth = box_linewidth
    ) +

      # All individual observations
      ggplot2::geom_point(
        data = combined_df,
        ggplot2::aes(
          x = plot_method,
          y = f1
        ),
        shape = point_shape,
        colour = point_color,
        fill = point_fill,
        alpha = point_alpha,
        size = point_size,
        position = ggplot2::position_jitter(
          width = jitter_width,
          height = 0,
          seed = 1
        )
      ) +

      # Optional representative-image marker
      {
        if (highlight_median) {
          ggplot2::geom_point(
            data = median_df,
            ggplot2::aes(
              x = plot_method,
              y = f1
            ),
            inherit.aes = FALSE,
            shape = 21,
            fill = NA,
            colour = median_color,
            stroke = median_stroke,
            size = median_size,
            position = ggplot2::position_jitter(
              width = jitter_width,
              height = 0,
              seed = 1
            )
          )
        }
      } +

      ggplot2::facet_wrap(
        ~source,
        nrow = 1,
        labeller = ggplot2::as_labeller(short_dataset_map)
      ) +

      ggplot2::scale_y_continuous(
        limits = c(0, 1),
        breaks = c(0, 0.25, 0.50, 0.75, 1.00),
        labels = c("0", "0.25", "0.50", "0.75", "1.00"),
        expand = ggplot2::expansion(mult = c(0.02, 0.03))
      ) +
      ggplot2::scale_x_discrete(
        limits = method_order,
        labels = method_labels,
        drop = FALSE
      ) +
      ggplot2::labs(
        x = NULL,
        y = "Per-image F1"
      ) +

      ggplot2::theme(
        legend.position = "none",
        axis.text.x = ggplot2::element_text(
          angle = 0,
          hjust = 0.5,
          vjust = 0.5
        ),
        axis.text.y = ggplot2::element_text(),
        strip.text = ggplot2::element_text(),
        plot.margin = ggplot2::margin(
          t = 0,
          r = right_margin_pt,
          b = 0,
          l = 4,
          unit = "pt"
        )
      ) +
      theme_x30 +
      cowplot::panel_border()
  }

  generalist_inf_best_vertical <- make_f1_boxplot_multi_best_vertical(
    model_list = list(
      stardist = stardist_inf_best,
      cellpose_sam = cellpose_inf_best,
      micro_sam = microsam_inf_best
    ),
    short_dataset_map = inf_dataset_map,
    source_order = inf_dataset_order,
    highlight_median_method = "stardist",
    highlight_median = FALSE,
    jitter_width = 0.12,
    right_margin_pt = 20
  )

  return(generalist_inf_best_vertical)
}

generalist_inf_best_vertical <- main()
generalist_inf_best_vertical

rm(main)

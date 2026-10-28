main <- function() {
  plot_cht_results_multi <- function(
      data_obj,
      metric_lab_map = c(
        cell_detected_frac = "% Cells in Pred CHT",
        single_dice = "DICE"
      ),
      y_lab = "Score"
  ) {
    all_df <- data_obj$data |>
      dplyr::mutate(
        metric = factor(
          metric,
          levels = c(
            "single_dice",
            "cell_detected_frac"
          )
        ),
        dataset_label = stringr::str_replace(
          as.character(dataset_label),
          stringr::regex(
            "\\bChem\\s+Screen\\b",
            ignore_case = TRUE
          ),
          "Opera Phenix"
        )
      )

    mean_df <- data_obj$mean_data |>
      dplyr::mutate(
        metric = factor(
          metric,
          levels = c(
            "single_dice",
            "cell_detected_frac"
          )
        ),
        dataset_label = stringr::str_replace(
          as.character(dataset_label),
          stringr::regex(
            "\\bChem\\s+Screen\\b",
            ignore_case = TRUE
          ),
          "Opera Phenix"
        )
      )

    plot <- ggplot2::ggplot() +
      ggplot2::geom_col(
        data = mean_df,
        ggplot2::aes(
          x = metric,
          y = mean_value,
          fill = method
        ),
        alpha = 0.4,
        color = "black",
        width = 0.70
      ) +
      ggplot2::geom_errorbar(
        data = mean_df,
        ggplot2::aes(
          x = metric,
          ymin = ymin,
          ymax = ymax
        ),
        width = 0.15,
        linewidth = 0.35,
        color = "black"
      ) +
      ggplot2::geom_jitter(
        data = all_df,
        ggplot2::aes(
          x = metric,
          y = value,
          fill = method
        ),
        shape = 21,
        color = "black",
        size = 1.7,
        width = 0.16,
        alpha = 0.8
      ) +
      ggplot2::facet_wrap(
        ~dataset_label,
        nrow = 1
      ) +
      ggplot2::labs(
        x = NULL,
        y = y_lab
      ) +
      ggplot2::scale_x_discrete(
        labels = metric_lab_map
      ) +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(
          mult = c(0.02, 0.04)
        )
      ) +
      ggplot2::scale_fill_manual(
        values = method_color_map,
        labels = method_label_map
      ) +
      theme_x30 +
      ggplot2::theme(
        legend.position = "none",
        strip.text = ggplot2::element_text(
          size = 6
        ),
        panel.spacing.x = grid::unit(
          0.15,
          "lines"
        )
      )

    return(plot)
  }

  cht_seg_plot <- plot_cht_results_multi(
    chosen_cht_model_val_data
  )

  return(cht_seg_plot)
}

cht_seg_plot <- main()

rm(main)

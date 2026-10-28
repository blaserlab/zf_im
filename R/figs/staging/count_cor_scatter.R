main <- function() {
  dataset_source_cols <- c(
    "chem_screen" = "#B8860B",
    "keyence" = "#E41A1C"
  )

  make_count_correlation_plot <- function(
      full_img_ns_met_df,
      full_pipeline_validation_inst_metrics,
      k_val_roots,
      cs_val_roots,
      short_dataset_map,
      include_ci = F
  ) {
    ih_df <- full_img_ns_met_df |>
      dplyr::filter(method == "interhuman") |>
      dplyr::transmute(
        root_name,
        dataset_source = dataset,
        first_annotator = count_first_annotator,
        comparison = "Second annotator",
        y_value = count_second_annotator
      ) |>
      dplyr::distinct()

    model_df <- full_pipeline_validation_inst_metrics |>
      dplyr::mutate(
        dataset_source = dplyr::case_when(
          root_name %in% k_val_roots ~ "keyence",
          root_name %in% cs_val_roots ~ "chem_screen",
          TRUE ~ NA_character_
        ),
        comparison = dplyr::case_when(
          dataset == "combined" ~ "Combined",
          dataset %in% c("keyence", "chem_screen") ~ "Dataset-specific",
          TRUE ~ NA_character_
        ),
        pred_count = tp + fp
      ) |>
      dplyr::filter(!is.na(dataset_source), !is.na(comparison)) |>
      dplyr::transmute(
        root_name,
        dataset_source,
        first_annotator = count_first_annotator,
        comparison,
        y_value = pred_count
      )

    plot_df <- dplyr::bind_rows(ih_df, model_df) |>
      dplyr::filter(!is.na(first_annotator), !is.na(y_value)) |>
      dplyr::mutate(
        comparison = factor(
          comparison,
          levels = c("Second annotator", "Combined", "Dataset-specific")
        ),
        dataset_source = factor(
          dataset_source,
          levels = c("keyence", "chem_screen")
        )
      )
    stat_df <- plot_df |>
      dplyr::group_by(dataset_source, comparison) |>
      dplyr::group_modify(~{
        dat <- .x

        fit <- stats::lm(y_value ~ first_annotator, data = dat)
        beta1 <- unname(stats::coef(fit)[["first_annotator"]])
        ci <- stats::confint(fit, level = 0.95)["first_annotator", ]
        r_val <- stats::cor(dat$first_annotator, dat$y_value, use = "complete.obs")

        tibble::tibble(
          r = r_val,
          beta1 = beta1,
          ci_low = unname(ci[1]),
          ci_high = unname(ci[2]),
          label = paste0(
            "r = ", sprintf("%.2f", r_val), "\n",
            "slope = ", sprintf("%.2f", beta1),
            if (include_ci) {
              paste0(
                "\nCI: [",
                sprintf("%.2f", ci[1]),
                ", ",
                sprintf("%.2f", ci[2]),
                "]"
              )
            } else {
              ""
            }
          )
          )
      }) |>
      dplyr::ungroup()

    plot <- ggplot2::ggplot(
      plot_df,
      ggplot2::aes(x = first_annotator, y = y_value)
    ) +
      ggplot2::geom_point(
        ggplot2::aes(fill = dataset_source),
        shape = 21,
        color = "black",
        alpha = 0.7,
        size = 2.5,
        stroke = 0.3
      ) +
      ggplot2::scale_fill_manual(values = dataset_source_cols) +
      ggplot2::geom_smooth(
        method = "lm",
        se = FALSE,
        color = "black",
        linewidth = 0.8
      ) +
      ggplot2::geom_abline(
        slope = 1,
        intercept = 0,
        linetype = "dashed",
        color = "grey40",
        linewidth = 0.5
      ) +
      ggplot2::geom_text(
        data = stat_df,
        ggplot2::aes(label = label),
        x = Inf, y = -Inf,
        inherit.aes = FALSE,
        hjust = 1.05,
        vjust = -0.3,
        size = 3.0,
        lineheight = 0.95
        ) +
      ggplot2::facet_grid(
         dataset_source ~ comparison,
        labeller = ggplot2::labeller(
          dataset_source = ggplot2::as_labeller(short_dataset_map)
        )
      ) +
      ggplot2::coord_cartesian(xlim = c(0, 150), ylim = c(0, 150), clip = "off") +
      ggplot2::labs(
        x = "First Annotator Count (GT)",
        y = NULL
      ) +
      theme(
        legend.position = "none"
        )
    return(plot)
    }

  count_cor_scatter <- make_count_correlation_plot(
    full_img_ns_met_df,
    full_pipeline_validation_inst_metrics,
    k_val_roots,
    cs_val_roots,
    short_dataset_map
  )

  return(count_cor_scatter)
}

count_cor_scatter <- main()

rm(main)

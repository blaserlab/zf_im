main <- function() {
  source(here::here("R", "helper_fxns", "source_per_img_metric_plotter.R"), local = TRUE)

  method_order_simple <- c(
    "interhuman",
    "cellpose_sam",
    "micro_sam",
    "stardist"
  )

  method_label_simple <- c(
    interhuman = "Human\nagreement",
    cellpose_sam = "Cellpose-SAM",
    micro_sam = "microSAM",
    stardist = "StarDist"
  )

  full_img_rescaled_df <- gen_comp_pw_full_img_met_df |>
    dplyr::filter(variant == "full_img")

  full_img_scaling_f1_df <- dplyr::bind_rows(
    plot_metrics_from_df(
      metrics_df = full_img_ns_met_df,
      metrics = c("f1"),
      color_map = method_color_map,
      label_map = method_label_map,
      metric_map = metric_hash,
      method_order_in = method_order,
      dataset_order_in = dataset_order,
      return_table = TRUE
    ) |>
      dplyr::filter(method != "interhuman") |>
      dplyr::mutate(plot_group = "No rescaling"),

    plot_metrics_from_df(
      metrics_df = full_img_rescaled_df,
      metrics = c("f1"),
      color_map = method_color_map,
      label_map = method_label_map,
      metric_map = metric_hash,
      method_order_in = method_order,
      dataset_order_in = dataset_order,
      return_table = TRUE
    ) |>
      dplyr::filter(method != "interhuman") |>
      dplyr::mutate(plot_group = "Diameter normalized"),

    plot_metrics_from_df(
      metrics_df = full_img_ns_met_df,
      metrics = c("f1"),
      color_map = method_color_map,
      label_map = method_label_map,
      metric_map = metric_hash,
      method_order_in = method_order,
      dataset_order_in = dataset_order,
      return_table = TRUE
    ) |>
      dplyr::filter(method == "interhuman") |>
      dplyr::mutate(plot_group = "Human agreement")
  )


  plot_group_order <- c(
    "Human agreement",
    "No rescaling",
    "Diameter normalized"
  )

  rescale_color_map <- c(
    "Human agreement" = "grey70",
    "No rescaling" = "#009E73",
    "Diameter normalized" = "#D95F02"
  )

  full_img_scaling_f1_simple_df <- full_img_scaling_f1_df |>
    dplyr::mutate(
      method = factor(
        as.character(method),
        levels = method_order_simple
      ),
      plot_group = factor(
        as.character(plot_group),
        levels = plot_group_order
      )
    )

  f1_comp_fullimg_rescale_faceted_simple <- ggplot2::ggplot(
    full_img_scaling_f1_simple_df,
    ggplot2::aes(
      x = method,
      y = value,
      fill = plot_group,
      group = interaction(method, plot_group)
    )
  ) +
    ggplot2::geom_point(
      position = ggplot2::position_jitterdodge(
        jitter.width = 0.20,
        jitter.height = 0,
        dodge.width = 0.62,
        seed = 1
      ),
      shape = 21,
      colour = "black",
      stroke = 0.25,
      alpha = 0.78,
      size = 1.45
    ) +
    ggplot2::geom_boxplot(
      position = ggplot2::position_dodge(width = 0.62),
      width = 0.34,
      outlier.shape = NA,
      alpha = 0.16,
      linewidth = 0.35,
      colour = "black"
    ) +
    ggplot2::facet_wrap(
      ~dataset,
      nrow = 1,
      labeller = ggplot2::as_labeller(short_dataset_map)
    ) +
    ggplot2::scale_x_discrete(
      limits = method_order_simple,
      labels = method_label_simple,
      drop = FALSE,
      expand = ggplot2::expansion(add = 0.25)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      breaks = c(0, 0.25, 0.50, 0.75, 1.00),
      labels = c("0", "0.25", "0.50", "0.75", "1.00"),
      expand = ggplot2::expansion(mult = c(0.02, 0.03))
    ) +
    ggplot2::scale_fill_manual(
      values = rescale_color_map,
      breaks = plot_group_order,
      name = NULL,
      drop = TRUE
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(
          alpha = 0.8,
          size = 2.6,
          shape = 21,
          colour = "black"
        )
      )
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Per-image F1"
    ) +
    ggplot2::theme(
      legend.position = "top",
      legend.direction = "horizontal",
      axis.text.x = ggplot2::element_text(
        angle = 0,
        hjust = 0.5,
        vjust = 0.5
      ),
      plot.margin = ggplot2::margin(
        l = 2,
        r = 30,
        t = 2,
        b = 2,
        unit = "pt"
      )
    ) +
    theme_x30 +
    cowplot::panel_border()

  return(f1_comp_fullimg_rescale_faceted_simple)
}

f1_comp_fullimg_rescale_faceted_simple <- main()
f1_comp_fullimg_rescale_faceted_simple

rm(main)

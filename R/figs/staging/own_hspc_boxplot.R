main <- function() {
  source_order <- c("keyence", "chem_screen")

  prepare_interhuman_pipeline_data <- function(
      full_img_ns_met_df,
      full_pipeline_validation_inst_metrics,
      k_val_roots,
      cs_val_roots
  ) {
    ih <- full_img_ns_met_df |>
      dplyr::filter(method == "interhuman") |>
      dplyr::mutate(
        source = dataset,
        train_type = "Human agreement",
        fill_group = "interhuman",
        average_annotator_count = (count_first_annotator + count_second_annotator) / 2
      )

    ih_counts <- ih |>
      dplyr::select(root_name, average_annotator_count) |>
      dplyr::distinct()

    pl <- full_pipeline_validation_inst_metrics |>
      dplyr::mutate(
        source = dplyr::case_when(
          root_name %in% k_val_roots ~ "keyence",
          root_name %in% cs_val_roots ~ "chem_screen",
          TRUE ~ NA_character_
        ),
        train_type = dplyr::case_when(
          dataset == "combined" ~ "Combined",
          dataset %in% c("keyence", "chem_screen") ~ "Dataset-specific",
          TRUE ~ NA_character_
        ),
        fill_group = dplyr::case_when(
          source == "keyence" ~ "keyence",
          source == "chem_screen" ~ "chem_screen",
          TRUE ~ NA_character_
        )
      ) |>
      dplyr::left_join(ih_counts, by = "root_name")

    common_cols <- intersect(names(pl), names(ih))

    dplyr::bind_rows(
      pl |> dplyr::select(dplyr::all_of(common_cols)),
      ih |> dplyr::select(dplyr::all_of(common_cols))
    )
  }

  make_f1_boxplot <- function(
      both,
      method_color_map,
      short_dataset_map,
      source_order
  ) {
    train_type_order <- c(
      "Human agreement",
      "Combined",
      "Dataset-specific"
    )

    shape_map <- c(
      "Human agreement" = 21,
      "Combined" = 22,
      "Dataset-specific" = 21
    )

    present_train_type_order <- intersect(train_type_order, unique(both$train_type))
    present_source_order <- intersect(source_order, unique(both$source))

    plot_df <- both |>
      dplyr::filter(
        !is.na(source),
        !is.na(train_type),
        !is.na(f1),
        train_type %in% present_train_type_order,
        source %in% present_source_order
      ) |>
      dplyr::mutate(
        train_type = factor(train_type, levels = present_train_type_order),
        source = factor(source, levels = present_source_order)
      )

    ggplot2::ggplot(
      plot_df,
      ggplot2::aes(
        x = train_type,
        y = f1,
        fill = fill_group,
        shape = train_type
      )
    ) +
      ggplot2::geom_point(
        colour = "black",
        stroke = 0.3,
        alpha = 0.35,
        size = 3,
        position = ggplot2::position_jitter(width = 0.15, height = 0)
      ) +
      ggplot2::geom_boxplot(
        width = 0.30,
        outlier.shape = NA,
        alpha = 0.35,
        linewidth = 0.3,
        colour = "black"
      ) +
      ggplot2::scale_shape_manual(
        values = shape_map,
        drop = TRUE
      ) +
      ggplot2::scale_y_continuous(
        limits = c(0, 1),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::scale_fill_manual(
        values = method_color_map,
        drop = TRUE
      ) +
      ggplot2::facet_wrap(
        ~source,
        ncol = 1,
        labeller = ggplot2::as_labeller(short_dataset_map)
      ) +
      ggplot2::labs(
        x = NULL,
        y = "Per-image F1 @ IoU 0.5",
        fill = NULL,
        shape = NULL
      ) +
      theme_x30 +
      ggplot2::theme(
        legend.position = "none"
      )
  }

  pple_data <- prepare_interhuman_pipeline_data(
    full_img_ns_met_df = full_img_ns_met_df,
    full_pipeline_validation_inst_metrics = full_pipeline_validation_inst_metrics,
    k_val_roots = k_val_roots,
    cs_val_roots = cs_val_roots
  )

  own_hspc_boxplot <- make_f1_boxplot(
    both = pple_data,
    method_color_map = method_color_map,
    short_dataset_map = short_dataset_map,
    source_order = source_order
  )

  return(own_hspc_boxplot)
}

own_hspc_boxplot <- main()

rm(main)

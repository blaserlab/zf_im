library(ggtext)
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
      train_type = "interhuman",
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
        dataset == "combined" ~ "combined",
        dataset %in% c("keyence", "chem_screen") ~ "model_spec",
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
    method_label_map,
    method_color_map,
    short_dataset_map,
    source_order
) {
  train_type_order <- c("interhuman", "model_spec", "combined")
  shape_map <- c(interhuman = 21, model_spec = 21, combined = 22)

  present_train_type_order <- intersect(train_type_order, unique(both$train_type))
  present_source_order <- intersect(source_order, unique(both$source))

  x_label_fallback <- c(
    interhuman = "Interhuman",
    model_spec = "Model-specific",
    combined = "Combined"
  )
  x_labels <- x_label_fallback
  x_labels[names(method_label_map)] <- method_label_map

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

  ggplot2::ggplot(plot_df, ggplot2::aes(
    x = train_type,
    y = f1,
    fill = fill_group,
    shape = train_type
  )) +
    ggplot2::scale_shape_manual(values = shape_map) +
    ggplot2::geom_boxplot(
      width = 0.15,
      outlier.shape = NA,
      alpha = 0.35,
      linewidth = 0.3,
      colour = "black"
    ) +
    ggplot2::geom_point(
      colour = "black",
      stroke = 0.3,
      alpha = 0.35,
      size = 3,
      position = ggplot2::position_jitter(width = 0.15, height = 0)
    ) +
    ggplot2::scale_x_discrete(labels = x_labels, drop = TRUE) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::scale_fill_manual(values = method_color_map, drop = TRUE) +
    facet_wrap(~source, ncol=1, labeller = ggplot2::as_labeller(short_dataset_map))  +
    ggplot2::labs(x = NULL, y = "Per-Img F1 IoU 0.5", fill = NULL) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = -30, hjust = 0, vjust = 1),
      strip.text.y.left = ggplot2::element_text(angle = 90),
      legend.position = "none"
      )
}

pple_data <- prepare_interhuman_pipeline_data(full_img_ns_met_df,
                                     full_pipeline_validation_inst_metrics,
                                     k_val_roots,
                                     cs_val_roots
                                     )
own_hspc_boxplot <- make_f1_boxplot(pple_data,
                                    method_label_map,
                                    method_color_map,
                                    short_dataset_map,
                                    source_order
                                    )



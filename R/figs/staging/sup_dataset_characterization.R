main <- function() {
  make_dataset_split_gt_table_from_data <- function(
      table_data,
      metric_labels,
      show_metadata_columns = TRUE
  ) {
    column_labels <- c(
      list(
        microscope = "Microscope",
        magnification = "Magnification"
      ),
      metric_labels
    )

    hidden_columns <- c("dataset_name", "split_dir")

    if (!show_metadata_columns) {
      hidden_columns <- c(hidden_columns, "microscope", "magnification")
    }

    gt_table <- gt::gt(
      table_data,
      rowname_col = "split",
      groupname_col = "dataset_label"
    ) |>
      gt::cols_hide(columns = hidden_columns) |>
      gt::cols_label(.list = column_labels) |>
      gt::tab_stubhead(label = "Dataset") |>
      gt::sub_missing(
        columns = c("microscope", "magnification"),
        missing_text = ""
      ) |>
      gt::tab_options(
        row_group.as_column = TRUE,
        table.font.size = gt::px(8),
        column_labels.font.size = gt::px(8),
        row_group.font.size = gt::px(8),
        data_row.padding = gt::px(1)
      ) |>
      gt::text_transform(
        locations = gt::cells_row_groups(),
        fn = function(x) lapply(x, gt::html)
      )

    gt_table
  }

  combined_table_data <- dataset_characterization_df$combined$table_data |>
    dplyr::mutate(
      dataset_name = stringr::str_replace_all(
        as.character(dataset_name),
        stringr::regex(
          "\\bChem\\s+Screen\\b",
          ignore_case = TRUE
        ),
        "Opera Phenix"
      ),
      # Display-only relabel; dataset identifiers in the data package are unchanged
      dataset_name = stringr::str_replace_all(
        dataset_name,
        stringr::fixed("CD41-GFP flk-mCherry"),
        "cd41:GFP;kdrl:mCherry"
      ),
      # Display-only correction; Keyence images were acquired at 10x
      magnification = dplyr::if_else(
        dataset_name == "Keyence",
        "10x",
        magnification
      ),
      dataset_label = sprintf(
        paste0(
          "<b><i>%s</i></b><br>",
          "<b>Microscope</b> %s<br>",
          "<b>Magnification</b> %s"
        ),
        dataset_name,
        microscope,
        magnification
      )
    )

  gt_sup_ds_character_table <- make_dataset_split_gt_table_from_data(
    table_data = combined_table_data,
    # Display-only relabel; the metric is pixels per annotated HSPC
    metric_labels = replace(
      dataset_characterization_df$metric_labels,
      "cell_size_mean_sd",
      "HSPC area (px\u00b2), mean \u00b1 SD"
    ),
    show_metadata_columns =
      dataset_characterization_df$combined$show_metadata_columns
  )

  return(gt_sup_ds_character_table)
}

gt_sup_ds_character_table <- main()

rm(main)

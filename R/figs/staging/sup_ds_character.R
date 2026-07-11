# Dataset characterization manuscript tables ------------------------------
#
# Use this after running zf_cht_cell_counter.analysis.characterize_dataset_directory()
# in Python with output_dir set. The Python function writes a
# *_split_summary.csv file; this R helper reshapes one or more of those CSVs
# into manuscript-friendly tables. Use make_dataset_split_metric_table()
# for one metric per row and split columns, or make_dataset_split_gt_table()
# for a gt table with one split per row and metrics as columns.

normalize_split_summary_paths <- function(split_summary_paths) {
  paths <- unlist(split_summary_paths, use.names = FALSE)
  if (length(paths) == 0) {
    stop("Provide at least one split summary CSV path or output directory.", call. = FALSE)
  }

  expanded <- unlist(lapply(paths, function(path) {
    if (dir.exists(path)) {
      list.files(
        path,
        pattern = "_split_summary[.]csv$",
        full.names = TRUE
      )
    } else {
      path
    }
  }), use.names = FALSE)

  if (length(expanded) == 0) {
    stop(
      "No *_split_summary.csv files were found in the provided path(s).",
      call. = FALSE
    )
  }

  missing <- expanded[!file.exists(expanded)]
  if (length(missing) > 0) {
    stop(
      "Could not find split summary path(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  expanded
}

read_dataset_split_summaries <- function(split_summary_paths) {
  paths <- normalize_split_summary_paths(split_summary_paths)
  summaries <- lapply(paths, function(path) {
    df <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
    df$.source_path <- normalizePath(path, mustWork = TRUE)
    df
  })

  row_bind_fill(summaries)
}

row_bind_fill <- function(dfs) {
  all_names <- unique(unlist(lapply(dfs, names), use.names = FALSE))
  dfs <- lapply(dfs, function(df) {
    missing_names <- setdiff(all_names, names(df))
    for (missing_name in missing_names) {
      df[[missing_name]] <- NA
    }
    df[, all_names, drop = FALSE]
  })

  do.call(rbind, dfs)
}

make_dataset_split_metric_table <- function(
    split_summary_paths,
    dataset_metadata = NULL,
    microscope = NULL,
    magnification = NULL,
    split_order = c("all", "train", "test", "validation"),
    output_path = NULL,
    digits = 2
) {
  split_summary <- read_dataset_split_summaries(split_summary_paths)
  required_cols <- c("dataset_name", "split_dir")
  missing_cols <- setdiff(required_cols, names(split_summary))
  if (length(missing_cols) > 0) {
    stop(
      "Split summary CSV is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  dataset_names <- unique(split_summary$dataset_name)
  metadata <- prepare_dataset_metadata(
    dataset_names = dataset_names,
    dataset_metadata = dataset_metadata,
    microscope = microscope,
    magnification = magnification
  )

  metric_specs <- default_dataset_metric_specs(include_hw_counts = TRUE)
  rows <- list()
  row_index <- 1

  for (dataset_name in dataset_names) {
    dataset_summary <- split_summary[split_summary$dataset_name == dataset_name, , drop = FALSE]
    dataset_metadata_row <- metadata[metadata$dataset_name == dataset_name, , drop = FALSE]

    for (metric_spec in metric_specs) {
      row <- data.frame(
        dataset_name = dataset_name,
        microscope = first_or_na(dataset_metadata_row, "microscope"),
        magnification = first_or_na(dataset_metadata_row, "magnification"),
        metric = metric_spec$label,
        stringsAsFactors = FALSE
      )

      for (split_name in split_order) {
        split_row <- dataset_summary[dataset_summary$split_dir == split_name, , drop = FALSE]
        row[[split_name]] <- metric_spec$value(split_row, digits)
      }

      rows[[row_index]] <- row
      row_index <- row_index + 1
    }
  }

  table <- do.call(rbind, rows)

  if (!is.null(output_path)) {
    output_path <- path.expand(output_path)
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    write.csv(table, output_path, row.names = FALSE)
  }

  table
}


make_dataset_split_gt_data <- function(
    split_summary_paths,
    dataset_metadata = NULL,
    microscope = NULL,
    magnification = NULL,
    split_order = c("all", "train", "test", "validation"),
    split_labels = default_split_labels(),
    digits = 2
) {
  split_summary <- read_dataset_split_summaries(split_summary_paths)
  required_cols <- c("dataset_name", "split_dir")
  missing_cols <- setdiff(required_cols, names(split_summary))
  if (length(missing_cols) > 0) {
    stop(
      "Split summary CSV is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  dataset_names <- unique(split_summary$dataset_name)
  metadata <- prepare_dataset_metadata(
    dataset_names = dataset_names,
    dataset_metadata = dataset_metadata,
    microscope = microscope,
    magnification = magnification
  )
  metric_specs <- default_dataset_metric_specs(include_hw_counts = FALSE)
  rows <- list()
  row_index <- 1

  for (dataset_name in dataset_names) {
    dataset_summary <- split_summary[split_summary$dataset_name == dataset_name, , drop = FALSE]
    dataset_metadata_row <- metadata[metadata$dataset_name == dataset_name, , drop = FALSE]
    microscope_value <- first_or_na(dataset_metadata_row, "microscope")
    magnification_value <- first_or_na(dataset_metadata_row, "magnification")
    dataset_label <- make_dataset_group_label(
      dataset_name = dataset_name,
      microscope = microscope_value,
      magnification = magnification_value
    )

    for (split_name in split_order) {
      split_row <- dataset_summary[dataset_summary$split_dir == split_name, , drop = FALSE]
      row <- list(
        dataset_name = dataset_name,
        microscope = microscope_value,
        magnification = magnification_value,
        dataset_label = dataset_label,
        split_dir = split_name,
        split = lookup_split_label(split_name, split_row, split_labels)
      )

      for (metric_spec in metric_specs) {
        row[[metric_spec$id]] <- metric_spec$value(split_row, digits)
      }

      rows[[row_index]] <- as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
      row_index <- row_index + 1
    }
  }

  row_bind_fill(rows)
}

make_dataset_split_gt_table <- function(
    split_summary_paths,
    dataset_metadata = NULL,
    microscope = NULL,
    magnification = NULL,
    split_order = c("all", "train", "test", "validation"),
    split_labels = default_split_labels(),
    output_path = NULL,
    digits = 2,
    show_metadata_columns = TRUE
) {
  if (!requireNamespace("gt", quietly = TRUE)) {
    stop(
      "The gt package is required for make_dataset_split_gt_table(). Install it with install.packages('gt').",
      call. = FALSE
    )
  }

  table_data <- make_dataset_split_gt_data(
    split_summary_paths = split_summary_paths,
    dataset_metadata = dataset_metadata,
    microscope = microscope,
    magnification = magnification,
    split_order = split_order,
    split_labels = split_labels,
    digits = digits
  )
  metric_specs <- default_dataset_metric_specs(include_hw_counts = FALSE)
  metric_labels <- stats::setNames(
    lapply(metric_specs, function(metric_spec) metric_spec$label),
    vapply(metric_specs, function(metric_spec) metric_spec$id, character(1))
  )
  column_labels <- c(
    list(microscope = "Microscope", magnification = "Magnification"),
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
    gt::sub_missing(columns = c("microscope", "magnification"), missing_text = "") |>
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

  if (!is.null(output_path)) {
    output_path <- path.expand(output_path)
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    gt::gtsave(gt_table, filename = output_path)
  }

  gt_table
}

default_split_labels <- function() {
  c(
    all = "All images",
    train = "Training",
    test = "Tuning / in-training validation",
    validation = "Independent test"
  )
}

lookup_split_label <- function(split_name, split_row, split_labels = default_split_labels()) {
  if (split_name %in% names(split_labels)) {
    return(unname(split_labels[[split_name]]))
  }
  split_role <- first_or_na(split_row, "split_role")
  if (!is.na(split_role) && split_role != "") {
    return(split_role)
  }
  split_name
}

make_dataset_group_label <- function(dataset_name, microscope = NA_character_, magnification = NA_character_) {
  metadata_lines <- c(
    if (!is_blank_value(microscope)) paste0("<b>Microscope</b> ", microscope) else NULL,
    if (!is_blank_value(magnification)) paste0("<b>Magnification</b> ", magnification) else NULL
  )

  if (length(metadata_lines) == 0) {
    return(paste0("<b><i>", dataset_name, "</i></b>"))
  }

  paste(
    c(
      paste0("<b><i>", dataset_name, "</i></b>"),
      metadata_lines
    ),
    collapse = "<br>"
  )
}

prepare_dataset_metadata <- function(
    dataset_names,
    dataset_metadata = NULL,
    microscope = NULL,
    magnification = NULL
) {
  metadata <- data.frame(
    dataset_name = dataset_names,
    microscope = vapply(dataset_names, lookup_optional_metadata, character(1), value = microscope),
    magnification = vapply(dataset_names, lookup_optional_metadata, character(1), value = magnification),
    stringsAsFactors = FALSE
  )

  if (!is.null(dataset_metadata)) {
    dataset_metadata <- normalize_dataset_metadata_columns(dataset_metadata)
    if (!"dataset_name" %in% names(dataset_metadata)) {
      stop("dataset_metadata must include a dataset_name column.", call. = FALSE)
    }
    if (!"microscope" %in% names(dataset_metadata)) {
      dataset_metadata$microscope <- NA_character_
    }
    if (!"magnification" %in% names(dataset_metadata)) {
      dataset_metadata$magnification <- NA_character_
    }

    metadata <- merge(
      metadata,
      dataset_metadata[, c("dataset_name", "microscope", "magnification")],
      by = "dataset_name",
      all.x = TRUE,
      suffixes = c("", "_provided")
    )
    metadata$microscope <- prefer_provided(metadata$microscope_provided, metadata$microscope)
    metadata$magnification <- prefer_provided(metadata$magnification_provided, metadata$magnification)
    metadata$microscope_provided <- NULL
    metadata$magnification_provided <- NULL
  }

  metadata
}

normalize_dataset_metadata_columns <- function(dataset_metadata) {
  metadata_names <- names(dataset_metadata)
  lower_names <- tolower(metadata_names)
  rename_if_present <- function(target_name, aliases) {
    if (target_name %in% names(dataset_metadata)) {
      return()
    }
    match_index <- match(TRUE, lower_names %in% aliases)
    if (!is.na(match_index)) {
      names(dataset_metadata)[match_index] <<- target_name
    }
  }

  rename_if_present("dataset_name", c("dataset", "dataset_name", "dataset name"))
  rename_if_present("microscope", c("microscope", "scope"))
  rename_if_present("magnification", c("magnification", "mag"))
  dataset_metadata
}


lookup_optional_metadata <- function(dataset_name, value = NULL) {
  if (is.null(value)) {
    return(NA_character_)
  }
  if (!is.null(names(value)) && dataset_name %in% names(value)) {
    return(as.character(value[[dataset_name]]))
  }
  if (length(value) == 1 && is.null(names(value))) {
    return(as.character(value))
  }
  NA_character_
}

prefer_provided <- function(provided, fallback) {
  provided_missing <- is.na(provided) | provided == ""
  provided[provided_missing] <- fallback[provided_missing]
  provided
}

default_dataset_metric_specs <- function(include_hw_counts = TRUE) {
  metric_specs <- list(
    list(id = "images", label = "Images", value = function(row, digits) format_count(row, "images")),
    list(id = "image_percent_of_dataset", label = "% of dataset", value = function(row, digits) format_number(row, "image_percent_of_dataset", digits)),
    list(id = "hspc_instances", label = "HSPC instances", value = function(row, digits) format_count(row, "hspc_instances_total")),
    list(id = "hspc_instances_mean_sd", label = "HSPCs/image, mean ± SD", value = function(row, digits) format_mean_sd(row, "hspc_instances_mean_per_image", "hspc_instances_sd_per_image", digits)),
    list(id = "cell_size_mean_sd", label = "Cell size (px), mean ± SD", value = function(row, digits) format_mean_sd(row, "cell_size_px_mean", "cell_size_px_sd", digits)),
    list(id = "height_mean_sd", label = "Height (px), mean ± SD", value = function(row, digits) format_mean_sd(row, "height_px_mean", "height_px_sd", digits)),
    list(id = "width_mean_sd", label = "Width (px), mean ± SD", value = function(row, digits) format_mean_sd(row, "width_px_mean", "width_px_sd", digits)),
    list(id = "cht_area_fraction_mean_sd", label = "CHT area fraction, mean ± SD", value = function(row, digits) format_mean_sd(row, "cht_area_fraction_mean", "cht_area_fraction_sd", digits)),
    list(id = "imaging_date_counts", label = "Imaging dates", value = function(row, digits) format_text(row, "imaging_day_distribution")),
    # list(id = "treatment_counts", label = "Treatment counts", value = function(row, digits) format_text(row, "treatment_distribution")),
    list(id = "genotype_counts", label = "Genotype", value = function(row, digits) format_text(row, "genotype_distribution")),
    list(id = "imaging_time_counts", label = "Imaging time", value = function(row, digits) format_text(row, "imaging_time_distribution")
    )
  )

  if (!include_hw_counts) {
    metric_specs <- Filter(function(metric_spec) metric_spec$id != "hw_counts", metric_specs)
  }

  metric_specs
}

first_or_na <- function(row, column) {
  if (nrow(row) == 0 || !column %in% names(row)) {
    return(NA_character_)
  }
  as.character(row[[column]][1])
}

value_or_na <- function(row, column) {
  if (nrow(row) == 0 || !column %in% names(row)) {
    return(NA)
  }
  row[[column]][1]
}

is_blank_value <- function(value) {
  length(value) == 0 || is.na(value) || value == ""
}

format_count <- function(row, column) {
  value <- suppressWarnings(as.numeric(value_or_na(row, column)))
  if (is_blank_value(value)) {
    return("")
  }
  formatC(value, format = "f", digits = 0)
}

format_number <- function(row, column, digits = 2) {
  value <- suppressWarnings(as.numeric(value_or_na(row, column)))
  if (is_blank_value(value)) {
    return("")
  }
  formatC(value, format = "f", digits = digits)
}

format_mean_sd <- function(row, mean_column, sd_column, digits = 2) {
  mean_value <- suppressWarnings(as.numeric(value_or_na(row, mean_column)))
  sd_value <- suppressWarnings(as.numeric(value_or_na(row, sd_column)))
  if (is_blank_value(mean_value)) {
    return("")
  }
  if (is_blank_value(sd_value)) {
    return(formatC(mean_value, format = "f", digits = digits))
  }
  paste0(
    formatC(mean_value, format = "f", digits = digits),
    " ± ",
    formatC(sd_value, format = "f", digits = digits)
  )
}

format_range <- function(row, min_column, max_column, digits = 2) {
  min_value <- suppressWarnings(as.numeric(value_or_na(row, min_column)))
  max_value <- suppressWarnings(as.numeric(value_or_na(row, max_column)))
  if (is_blank_value(min_value) || is_blank_value(max_value)) {
    return("")
  }
  paste0(
    formatC(min_value, format = "f", digits = digits),
    "-",
    formatC(max_value, format = "f", digits = digits)
  )
}

format_text <- function(row, column) {
  value <- value_or_na(row, column)
  if (is_blank_value(value)) {
    return("")
  }
  as.character(value)
}


# dataset_metadata <- data.frame(
#   dataset_name = c("Keyence", "Chem Screen"),
#   microscope = c("Keyence BZ-X710", "Opera Phenix\nHigh-Content"),
#   magnification = c("20x", "10x"),
#   stringsAsFactors = FALSE
# )
#
# gt_sup_ds_character_table <- make_dataset_split_gt_table(
#   split_summary_paths = c(
#     "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table/csvs/Keyence_split_summary.csv",
#     "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table/csvs/Chem_screen_split_summary.csv"
#   ),
#   dataset_metadata = dataset_metadata,
#   output_path = "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table/combined_ds_split_1.png",
#   show_metadata_columns=F
# )

uw_metadata <- data.frame(
  dataset_name = c("CD41-GFP flk-mCherry"),
  microscope = c("Nikon A1plus"),
  magnification = c("25x"),
  stringsAsFactors = FALSE
)
uw_sup_ds_character_table <- make_dataset_split_gt_table(
  split_summary_paths = c("~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table/csvs/CD41-GFP_flk-mCherry_split_summary.csv"),
  dataset_metadata = uw_metadata,
  output_path = "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table/bio_info_upd/uw_ds_split.rtf",
  show_metadata_columns=F
)

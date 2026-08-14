source(here::here("R", "configs.R"))

save_table_outputs <- function(
    gt_table = NULL,
    table_data,
    stem,
    formats = c("docx", "pdf", "png"),
    format_args = list(),
    width_in = 7
) {
  valid_formats <- c("docx", "pdf", "png")
  invalid_formats <- setdiff(formats, valid_formats)
  if (is.null(gt_table)) {
    gt_table <- gt::gt(table_data)
  }
  if (length(invalid_formats) > 0) {
    stop(
      "Unsupported format(s): ",
      paste(invalid_formats, collapse = ", "),
      call. = FALSE
    )
  }

  if (!inherits(gt_table, "gt_tbl")) {
    stop("`gt_table` must be a gt table.", call. = FALSE)
  }

  if (!is.data.frame(table_data)) {
    stop("`table_data` must be a data frame.", call. = FALSE)
  }

  if (!exists("tables_out", inherits = TRUE)) {
    stop("`tables_out` must be defined in configs.R.", call. = FALSE)
  }

  dir.create(
    tables_out,
    recursive = TRUE,
    showWarnings = FALSE
  )

  make_word_table <- function(font_size, measure = FALSE) {
    word_table <- table_data |>
      flextable::flextable() |>
      flextable::theme_booktabs() |>
      flextable::font(
        fontname = "Arial",
        part = "all"
      ) |>
      flextable::fontsize(
        size = font_size,
        part = "all"
      ) |>
      flextable::bold(
        bold = TRUE,
        part = "header"
      ) |>
      flextable::valign(
        valign = "center",
        part = "all"
      ) |>
      flextable::align_text_col(
        align = "left"
      ) |>
      flextable::align_nottext_col(
        align = "right"
      ) |>
      flextable::padding(
        padding = 2,
        part = "all"
      )

    if (measure) {
      word_table <- word_table |>
        flextable::autofit()
    } else {
      word_table <- word_table |>
        flextable::set_table_properties(
          layout = "autofit",
          width = 1
        )
    }

    word_table
  }

  font_candidates <- c(9, 8.5, 8, 7.5, 7)
  font_size <- min(font_candidates)
  measured_width <- NA_real_
  fits_without_wrapping <- FALSE

  for (candidate in font_candidates) {
    measured_table <- make_word_table(
      font_size = candidate,
      measure = TRUE
    )

    candidate_width <- flextable::flextable_dim(
      measured_table,
      unit = "in"
    )$widths

    measured_width <- candidate_width

    if (is.finite(candidate_width) && candidate_width <= width_in) {
      font_size <- candidate
      fits_without_wrapping <- TRUE
      break
    }
  }

  message(
    sprintf(
      paste0(
        "Using %.1f pt for %d columns; ",
        "natural table width is %.2f inches%s."
      ),
      font_size,
      ncol(table_data),
      measured_width,
      if (fits_without_wrapping) {
        ""
      } else {
        "; Word will wrap cells to remain within 7 inches"
      }
    )
  )

  word_table <- make_word_table(
    font_size = font_size,
    measure = FALSE
  )

  width_px <- round(width_in * 96)
  font_size_px <- font_size * 96 / 72

  styled_gt_table <- gt_table |>
    gt::tab_options(
      table.width = gt::px(width_px),
      container.width = gt::px(width_px),
      table.layout = "fixed",
      table.font.names = c(
        "Times New Roman",
        "Liberation Sans"
        ),
      table.font.size = gt::px(font_size_px),
      column_labels.font.size = gt::px(font_size_px),
      column_labels.font.weight = "bold",
      column_labels.padding = gt::px(4),
      column_labels.padding.horizontal = gt::px(4),
      data_row.padding = gt::px(3),
      data_row.padding.horizontal = gt::px(4),
      table.margin.left = gt::px(0),
      table.margin.right = gt::px(0)
    )

  side_margin <- (8.5 - width_in) / 2

  word_section <- officer::prop_section(
    page_size = officer::page_size(
      orient = "portrait",
      width = 8.5,
      height = 11
    ),
    page_margins = officer::page_mar(
      top = 0.75,
      bottom = 0.75,
      left = side_margin,
      right = side_margin
    ),
    type = "continuous"
  )

  default_format_args <- list(
    docx = list(
      pr_section = word_section,
      align = "center"
    ),
    pdf = list(
      vwidth = width_px,
      zoom = 1,
      expand = 0
    ),
    png = list(
      vwidth = width_px,
      zoom = 2,
      expand = 0
    )
  )

  merge_arguments <- function(defaults, overrides) {
    if (is.null(overrides) || length(overrides) == 0) {
      return(defaults)
    }

    c(
      defaults[setdiff(names(defaults), names(overrides))],
      overrides
    )
  }

  output_paths <- character()

  for (extension in formats) {
    output_file <- file.path(
      tables_out,
      paste0(stem, ".", extension)
    )

    extra_args <- merge_arguments(
      defaults = default_format_args[[extension]],
      overrides = format_args[[extension]]
    )

    message("Saving: ", output_file)

    if (extension == "docx") {
      do.call(
        flextable::save_as_docx,
        c(
          list(
            values = list(word_table),
            path = output_file
          ),
          extra_args
        )
      )
    } else {
      do.call(
        gt::gtsave,
        c(
          list(
            data = styled_gt_table,
            filename = output_file
          ),
          extra_args
        )
      )
    }

    output_paths[[extension]] <- output_file
  }

  invisible(list(
    paths = output_paths,
    font_size_pt = font_size,
    measured_width_in = measured_width,
    gt_table = styled_gt_table,
    docx_table = word_table
  ))
}

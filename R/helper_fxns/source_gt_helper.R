source(here::here("R", "helper_fxns", "deliver_file.R"))

save_table_outputs <- function(
    gt_table,
    stem,
    formats = c("docx", "pdf", "png"),
    format_args = list(),
    width_in = 7,
    wrap_values = FALSE
) {
  valid_formats <- c("docx", "pdf", "png")
  invalid_formats <- setdiff(formats, valid_formats)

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

  if (
    !is.numeric(width_in) ||
    length(width_in) != 1L ||
    !is.finite(width_in) ||
    width_in <= 0 ||
    width_in > 8.5
  ) {
    stop(
      "`width_in` must be one number greater than 0 and at most 8.5.",
      call. = FALSE
    )
  }

  if (!exists("tables_out", inherits = TRUE)) {
    stop(
      "`tables_out` must be defined (e.g. in R/local_configs.R).",
      call. = FALSE
    )
  }

  # Render locally, then deliver to tables_out (local dir or rclone remote)
  staging_dir <- tempfile("tables_")
  dir.create(staging_dir, recursive = TRUE)
  on.exit(unlink(staging_dir, recursive = TRUE), add = TRUE)

  # Count the visible data and stub columns.
  displayed_data <- gt::extract_body(
    gt_table,
    build_stage = "init",
    incl_hidden_cols = FALSE,
    incl_stub_cols = TRUE,
    output = "word"
  )

  column_count <- ncol(displayed_data)

  font_size <- if (column_count <= 6) {
    9
  } else if (column_count <= 9) {
    8
  } else if (column_count <= 12) {
    7.5
  } else if (column_count <= 15) {
    7
  } else {
    6.5
  }

  width_px <- round(width_in * 96)
  font_size_px <- font_size * 96 / 72
  png_viewport_px <- width_px + 32L

  body_whitespace <- if (wrap_values) {
    "normal"
  } else {
    "nowrap"
  }

  styled_gt_table <- gt_table |>
    gt::tab_options(
      table.width = gt::px(width_px),
      container.width = gt::px(width_px),
      table.layout = "auto",

      table.font.names = c(
        "Times New Roman",
        "Liberation Serif"
      ),
      table.font.size = gt::px(font_size_px),
      column_labels.font.size = gt::px(font_size_px),
      column_labels.font.weight = "bold",

      # Dense body rows
      data_row.padding = gt::px(0),
      data_row.padding.horizontal = gt::px(2),

      # Dense group-heading rows
      row_group.padding = gt::px(1),
      row_group.padding.horizontal = gt::px(2),

      # Compact headers
      column_labels.padding = gt::px(2),
      column_labels.padding.horizontal = gt::px(2),

      # Thinner separators
      table_body.hlines.width = gt::px(0.5),
      row_group.border.top.width = gt::px(1),
      row_group.border.bottom.width = gt::px(1),

      table.margin.left = gt::px(0),
      table.margin.right = gt::px(0),

      # Tighter line spacing for PNG/PDF. gt sets overflow-x: hidden on cells,
      # which makes overflow-y compute to auto; with line-height 1.0 Chromium
      # then draws scroll arrows in each cell and clips descenders.
      table.additional_css = paste0(
        "tbody td, tbody th {",
        "line-height: 1.0;",
        "overflow: visible !important;",
        "}"
      )
    ) |>
    gt::tab_style(
      style = gt::cell_text(
        whitespace = body_whitespace,
        v_align = "middle"
      ),
      locations = list(
        gt::cells_body(columns = gt::everything()),
        gt::cells_stub(rows = gt::everything())
      )
    )

  default_format_args <- list(
    docx = list(),
    pdf = list(
      vwidth = width_px,
      zoom = 1,
      expand = 0
    ),
    png = list(
      vwidth = png_viewport_px,
      zoom = 2,
      expand = 5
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

  output_paths <- stats::setNames(
    file.path(
      staging_dir,
      paste0(stem, ".", formats)
    ),
    formats
  )

  for (extension in formats) {
    output_file <- output_paths[[extension]]

    message(
      "Saving: ",
      output_file,
      " (",
      font_size,
      " pt; ",
      column_count,
      " columns)"
    )

    do.call(
      gt::gtsave,
      c(
        list(
          data = styled_gt_table,
          filename = output_file
        ),
        merge_arguments(
          default_format_args[[extension]],
          format_args[[extension]]
        )
      )
    )

    if (extension == "docx") {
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
        )
      )

      word_doc <- officer::read_docx(output_file) |>
        officer::body_set_default_section(word_section)

      print(
        word_doc,
        target = output_file
      )
    }

    deliver_file(output_file, tables_out)
  }

  invisible(list(
    paths = stats::setNames(
      file.path(tables_out, basename(output_paths)),
      formats
    ),
    font_size_pt = font_size,
    column_count = column_count,
    gt_table = styled_gt_table
  ))
}

source(here::here("R", "configs.R"))

save_gt_outputs <- function(
    data,
    stem,
    formats,
    format_args = list()
) {
  valid_formats <- c("docx", "pdf", "png")

  if (!all(formats %in% valid_formats)) {
    stop(
      "Unsupported format(s): ",
      paste(setdiff(formats, valid_formats), collapse = ", ")
    )
  }

  for (extension in formats) {
    output_file <- file.path(
      tables_out,
      paste0(stem, ".", extension)
    )

    extra_args <- format_args[[extension]]

    if (is.null(extra_args)) {
      extra_args <- list()
    }

    message("Saving: ", output_file)

    do.call(
      gt::gtsave,
      c(
        list(
          data = data,
          filename = output_file
        ),
        extra_args
      )
    )
  }

  invisible(NULL)
}

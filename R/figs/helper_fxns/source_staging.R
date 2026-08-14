source_staging_figures <- function(
    staging_dir = here::here("R", "figs", "staging"),
    source_first = character(),
    exclude = character(),
    envir = .GlobalEnv
) {
  if (!dir.exists(staging_dir)) {
    stop(
      "Staging directory does not exist:\n",
      staging_dir,
      call. = FALSE
    )
  }

  all_files <- list.files(
    path = staging_dir,
    pattern = "\\.R$",
    recursive = TRUE,
    full.names = TRUE
  )

  if (length(all_files) == 0) {
    stop(
      "No R files were found in:\n",
      staging_dir,
      call. = FALSE
    )
  }

  # Exclusions are matched by filename.
  excluded_names <- basename(exclude)

  unknown_exclusions <- setdiff(
    excluded_names,
    basename(all_files)
  )

  if (length(unknown_exclusions) > 0) {
    warning(
      "Excluded staging files were not found: ",
      paste(unknown_exclusions, collapse = ", "),
      call. = FALSE
    )
  }

  excluded_files <- all_files[
    basename(all_files) %in% excluded_names
  ]

  # Resolve the files that must be sourced first.
  first_files <- purrr::map_chr(
    source_first,
    function(requested_file) {
      matches <- all_files[
        basename(all_files) == basename(requested_file)
      ]

      if (length(matches) == 0) {
        stop(
          "Priority staging file was not found: ",
          requested_file,
          call. = FALSE
        )
      }

      if (length(matches) > 1) {
        stop(
          "Multiple staging files have the basename '",
          basename(requested_file),
          "':\n",
          paste(matches, collapse = "\n"),
          call. = FALSE
        )
      }

      matches[[1]]
    }
  )

  first_files <- unique(first_files)

  conflicting_files <- intersect(
    first_files,
    excluded_files
  )

  if (length(conflicting_files) > 0) {
    stop(
      "Files cannot be both prioritized and excluded:\n",
      paste(conflicting_files, collapse = "\n"),
      call. = FALSE
    )
  }

  remaining_files <- setdiff(
    all_files,
    c(first_files, excluded_files)
  )

  files_to_source <- c(
    first_files,
    sort(remaining_files)
  )

  n_files <- length(files_to_source)

  purrr::iwalk(
    files_to_source,
    function(file, index) {
      message(
        sprintf(
          "[%d/%d] Sourcing: %s",
          index,
          n_files,
          file
        )
      )

      tryCatch(
        sys.source(
          file,
          envir = envir
        ),
        error = function(e) {
          stop(
            sprintf(
              paste0(
                "Failed while sourcing file [%d/%d]:\n",
                "%s\n\n",
                "Underlying error:\n%s"
              ),
              index,
              n_files,
              file,
              conditionMessage(e)
            ),
            call. = FALSE
          )
        }
      )

      message(
        sprintf(
          "[%d/%d] Finished: %s",
          index,
          n_files,
          basename(file)
        )
      )
    }
  )

  invisible(files_to_source)
}

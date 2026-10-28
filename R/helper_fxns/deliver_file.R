# Output destinations (figs_out, tables_out) may be either a plain directory
# or an rclone remote such as "myremote:path/to/dir".

is_rclone_path <- function(path) {
  # Two or more characters before the colon, so Windows drive letters
  # (e.g. "C:/") are not mistaken for remotes
  grepl("^[A-Za-z0-9_.-]{2,}:", as.character(path))
}

# Copy a finished local file into `destination_dir`, using rclone for remotes
deliver_file <- function(local_file, destination_dir) {
  stopifnot(file.exists(local_file))

  if (is_rclone_path(destination_dir)) {
    destination <- paste0(
      sub("/+$", "", destination_dir),
      "/",
      basename(local_file)
    )

    status <- system2(
      "rclone",
      args = c(
        "copyto",
        shQuote(normalizePath(local_file)),
        shQuote(destination)
      )
    )

    if (status != 0L) {
      stop("rclone upload failed with exit status ", status, call. = FALSE)
    }
  } else {
    fs::dir_create(destination_dir)
    destination <- fs::path(destination_dir, basename(local_file))
    fs::file_copy(local_file, destination, overwrite = TRUE)
  }

  invisible(as.character(destination))
}

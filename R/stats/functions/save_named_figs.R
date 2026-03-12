save_named_fig_objects <- function(
    figs,
    outpath = figs_out,
    envir = parent.frame(),
    device = "pdf",
    width = 4,
    height = 4,
    dpi = 300
) {
  stopifnot(is.character(figs), length(figs) > 0)
  stopifnot(is.character(outpath), length(outpath) == 1)

  dir.create(outpath, recursive = TRUE, showWarnings = FALSE)

  purrr::walk(figs, function(fig) {
    obj_name <- fs::path_ext_remove(fs::path_file(fig))

    if (!exists(obj_name, envir = envir, inherits = FALSE)) {
      stop(glue::glue("Object '{obj_name}' was not found in the provided environment."))
    }

    obj <- get(obj_name, envir = envir, inherits = FALSE)
    save_path <- fs::path(outpath, paste0(obj_name, ".", device))

    if (inherits(obj, "ggplot")) {
      ggplot2::ggsave(
        filename = save_path,
        plot = obj,
        width = width,
        height = height,
        dpi = dpi,
        device = device
      )
      return(invisible(NULL))
    }

    if (inherits(obj, c("Heatmap", "HeatmapList", "AdditiveUnit"))) {
      dev <- tolower(device)

      if (dev == "pdf") {
        grDevices::pdf(
          file = save_path,
          width = width,
          height = height
        )
      } else if (dev == "png") {
        grDevices::png(
          filename = save_path,
          width = width,
          height = height,
          units = "in",
          res = dpi
        )
      } else {
        stop("ComplexHeatmap objects are supported only for device = 'pdf' or 'png'.")
      }

      ComplexHeatmap::draw(obj)
      grDevices::dev.off()
      return(invisible(NULL))
    }

    stop(glue::glue(
      "Object '{obj_name}' has unsupported class: {paste(class(obj), collapse = ', ')}"
    ))
  })

  invisible(NULL)
}

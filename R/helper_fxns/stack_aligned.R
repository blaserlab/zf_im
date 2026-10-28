# Stack fixed-aspect ggplots (theme(aspect.ratio = ...)) in one column with
# their left panel edges aligned.
#
# cowplot::plot_grid()/align_plots() cannot do this: grid centers a
# fixed-aspect gtable inside its cell, so plots with different natural widths
# end up with different left edges. Here each plot is measured in inches and
# placed at its natural size with cowplot::draw_plot().

# Inches of everything left of the first panel (axis titles, labels, margin).
left_width_in <- function(grob) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  first_panel <- min(grob$layout$l[grepl("^panel", grob$layout$name)])
  grob$widths[seq_len(first_panel - 1)] |>
    grid::convertWidth("in", valueOnly = TRUE) |>
    sum()
}

# Natural size of a gtable once the aspect ratio is respected, as fractions
# of a cell_w x cell_h (inches) cell.
natural_frac <- function(grob, cell_w, cell_h) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # absolute part (inches) and relative "null" part of a set of units
  split_units <- function(u, convert) {
    is_null <- grid::unitType(u) == "null"
    list(
      fixed = sum(convert(u[!is_null], "in", valueOnly = TRUE)),
      null = sum(as.numeric(u[is_null]))
    )
  }
  w <- split_units(grob$widths, grid::convertWidth)
  h <- split_units(grob$heights, grid::convertHeight)

  # inches per null unit; the tighter dimension wins
  null_in <- min((cell_w - w$fixed) / w$null, (cell_h - h$fixed) / h$null)

  c(
    w = (w$fixed + null_in * w$null) / cell_w,
    h = (h$fixed + null_in * h$null) / cell_h
  )
}

#' @param plots list of ggplots, top to bottom
#' @param rel_heights relative row heights; the first entry is an empty row
#'   above `plots`, so length(rel_heights) == length(plots) + 1
#' @param width,height figure size in inches
#' @return a ggdraw() canvas; add labels with draw_plot_label()
stack_aligned <- function(plots, rel_heights, width, height) {
  # ggplotGrob() measures text and needs a device; use a null one so no
  # Rplots.pdf is created under Rscript
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  grobs <- lapply(plots, ggplot2::ggplotGrob)
  lefts <- vapply(grobs, left_width_in, numeric(1))

  cell_h <- rel_heights / sum(rel_heights)
  # top edge of each plot's cell (the empty first row sits above them)
  cell_top <- 1 - cumsum(cell_h)[seq_along(grobs)]

  seq_along(grobs) |>
    lapply(\(i) {
      shift <- max(lefts) - lefts[[i]]
      avail_w <- width - shift
      frac <- natural_frac(grobs[[i]], avail_w, height * cell_h[[i + 1]])

      cowplot::draw_plot(
        grobs[[i]],
        x = shift / width,
        y = cell_top[[i]] - cell_h[[i + 1]] * frac[["h"]],
        width = frac[["w"]] * avail_w / width,
        height = cell_h[[i + 1]] * frac[["h"]]
      )
    }) |>
    purrr::reduce(`+`, .init = cowplot::ggdraw())
}

rot_method_label_map <- c(
  "cellpose_sam"        = "CP",
  "stardist"        = "SD",
  "micro_sam"       = "MS",
  "own_method"       = "OWN"
  )

make_rep_images_tight <- function(
    meta_df,
    out_path = NULL,
    dpi = 600,
    chem_width = 1286L,
    key_width = 640L,
    gap_px = 20L,
    label_w = 70L
) {
  stopifnot(requireNamespace("magick", quietly = TRUE))
  stopifnot(requireNamespace("dplyr", quietly = TRUE))
  stopifnot(all(c("method", "dataset_source", "overlap_path") %in% names(meta_df)))

  method_map <- if (exists("rot_method_label_map")) rot_method_label_map else c()
  color_map  <- if (exists("method_color_map")) method_color_map else c()
  method_order <- if (exists("method_order")) method_order else c()

  prep <- meta_df |>
    dplyr::mutate(
      overlap_path = path.expand(overlap_path),
      method_label = dplyr::recode(method, !!!as.list(method_map), .default = method),
      method_color = dplyr::recode(method, !!!as.list(color_map), .default = "black"),
      method_rank  = dplyr::if_else(
        is.na(match(method, method_order)),
        999L,
        match(method, method_order)
      )
    ) |>
    dplyr::filter(
      dataset_source %in% c("chem_screen", "keyence"),
      !is.na(overlap_path),
      file.exists(overlap_path)
    ) |>
    dplyr::arrange(method_rank)

  chem_df <- prep |>
    dplyr::filter(dataset_source == "chem_screen") |>
    dplyr::group_by(method) |>
    dplyr::slice(1) |>
    dplyr::ungroup()

  key_df <- prep |>
    dplyr::filter(dataset_source == "keyence") |>
    dplyr::group_by(method) |>
    dplyr::slice(1) |>
    dplyr::ungroup()

  paired_df <- chem_df |>
    dplyr::select(method, chem_path = overlap_path, method_label, method_color) |>
    dplyr::inner_join(
      key_df |>
        dplyr::select(method, key_path = overlap_path),
      by = "method"
    ) |>
    dplyr::mutate(
      method = factor(method, levels = method_order)
    ) |>
    dplyr::arrange(method)

  if (nrow(paired_df) == 0) {
    stop("No shared methods with both chem_screen and keyence rows.")
  }

  build_row <- function(chem_path, key_path, lbl, col) {
    chem <- magick::image_read(chem_path) |>
      magick::image_scale(paste0(chem_width), filter = "point")

    key <- magick::image_read(key_path) |>
      magick::image_scale(paste0(key_width), filter = "point")

    chem_info <- magick::image_info(chem)
    key_info  <- magick::image_info(key)
    row_h <- max(chem_info$height[[1]], key_info$height[[1]])

    pad_to_height <- function(img, target_h) {
      info <- magick::image_info(img)
      magick::image_extent(
        img,
        geometry = paste0(info$width[[1]], "x", target_h),
        gravity = "center",
        color = "white"
      )
    }

    chem <- pad_to_height(chem, row_h)
    key  <- pad_to_height(key, row_h)

    gap <- magick::image_blank(gap_px, row_h, color = "white")

    lbl_img <- magick::image_blank(label_w, row_h, color = "white") |>
      magick::image_annotate(
        text = lbl,
        gravity = "Center",
        size = 28,
        weight = 700,
        color = col,
        degrees = 270
      )

    magick::image_append(c(chem, gap, key, gap, lbl_img), stack = FALSE)
  }

  rows <- purrr::pmap(
    list(
      paired_df$chem_path,
      paired_df$key_path,
      paired_df$method_label,
      paired_df$method_color
    ),
    build_row
  )

  if (length(rows) == 1) {
    final <- rows[[1]]
  } else {
    row_width <- magick::image_info(rows[[1]])$width[[1]]
    gap_row <- magick::image_blank(row_width, gap_px, color = "white")

    pieces <- vector("list", length = length(rows) * 2 - 1)
    pieces[seq(1, length(pieces), by = 2)] <- rows
    pieces[seq(2, length(pieces), by = 2)] <- list(gap_row)

    final <- magick::image_append(do.call(c, pieces), stack = TRUE)
  }

  if (!is.null(out_path)) {
    magick::image_write(final, out_path, format = "png", density = dpi)
    message("Saved: ", out_path)
  }

  final
}

selected_comb_df <- combined_all_vals |>
  filter(dataset == "combined")

img <- make_rep_images_tight(
  meta_df =selected_comb_df,
  out_path = "rep_tight.png"
)
p_img <- patchwork::wrap_elements(
  full = grid::rasterGrob(img, interpolate = FALSE)
)

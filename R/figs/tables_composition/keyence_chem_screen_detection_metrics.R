# Per-image and overall detection-agreement tables for the keyence and
# chem_screen annotation sets (interhuman agreement comparisons).
#
# Moved out of R/globals.R: not currently consumed by any figure/table
# script, but kept as potentially useful tabular summaries.

safe_div <- function(num, den) {
  ifelse(den == 0, NA_real_, num / den)
}

calc_detection_metrics <- function(df, image_col = "image_id") {
  stopifnot(is.data.frame(df))

  req <- c(image_col, "tp", "fp", "fn")
  missing <- setdiff(req, names(df))
  if (length(missing) > 0) {
    stop("calc_detection_metrics: missing columns: ", paste(missing, collapse = ", "))
  }

  image_sym <- rlang::sym(image_col)

  per_image <- df %>%
    group_by(!!image_sym) %>%
    summarise(
      tp = sum(.data$tp, na.rm = TRUE),
      fp = sum(.data$fp, na.rm = TRUE),
      fn = sum(.data$fn, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      precision = safe_div(.data$tp, .data$tp + .data$fp),
      recall    = safe_div(.data$tp, .data$tp + .data$fn),
      f1        = safe_div(2 * .data$precision * .data$recall,
                           .data$precision + .data$recall)
    )

  overall <- per_image %>%
    summarise(
      n_images = n(),
      tp = sum(.data$tp, na.rm = TRUE),
      fp = sum(.data$fp, na.rm = TRUE),
      fn = sum(.data$fn, na.rm = TRUE),

      mean_overall_precision = safe_div(.data$tp, .data$tp + .data$fp),
      mean_overall_recall    = safe_div(.data$tp, .data$tp + .data$fn),
      mean_overall_f1        = safe_div(
        2 * .data$mean_overall_precision * .data$mean_overall_recall,
        .data$mean_overall_precision + .data$mean_overall_recall
      ),

      mean_perimg_precision = mean(.data$precision, na.rm = TRUE),
      mean_perimg_recall    = mean(.data$recall,    na.rm = TRUE),
      mean_perimg_f1        = mean(.data$f1,        na.rm = TRUE)
    )

  list(per_image = per_image, overall = overall)
}

## KEYENCE IMAGES
keyence_res <- calc_detection_metrics(keyence_annot_agmt, image_col = "root_name")
keyence_overall_tbl <- keyence_res$overall
keyence_per_image_tbl <- keyence_res$per_image

## CHEM SCREEN IMAGES
chem_screen_res <- calc_detection_metrics(chem_screen_annot_agmt, image_col = "root_name")
chem_screen_overall_tbl <- chem_screen_res$overall
chem_screen_per_image_tbl <- chem_screen_res$per_image

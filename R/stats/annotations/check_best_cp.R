library(tidyverse)
## this check is for our NO SCALE CELLPOSE SAM finetuning -- reran across many hyperparams
BASE_DIR <- "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img"
keyence_ns_dir <- file.path(BASE_DIR, "keyence", "cellpose_sam_50pct")
chem_screen_ns_dir <- file.path(BASE_DIR, "chem_screen", "cellpose_sam_noscale")
cmd_ns_dir <- file.path(BASE_DIR, "combined", "cellpose_sam_noscale")

get_best <- function(root_dir) {
  combined <- list.dirs(root_dir, recursive = FALSE, full.names = TRUE) |>
    map_dfr(function(folder) {
      csv_path <- list.files(
        folder,
        pattern = "validation_results.*\\.csv$",
        full.names = TRUE
      )

      if (length(csv_path) == 0) return(NULL)

      df <- readr::read_csv(csv_path[1], show_col_types = FALSE)

      if (!all(c("tp", "fp", "fn", "file") %in% names(df))) {
        message("Skipping ", folder, ": missing needed columns")
        return(NULL)
      }

      df <- df |>
        mutate(
          f1_img = if_else(
            (2 * tp + fp + fn) > 0,
            2 * tp / (2 * tp + fp + fn),
            NA_real_
          )
        )

      tibble(
        folder = folder,
        csv_path = csv_path[1],
        median_f1_img = median(df$f1_img, na.rm = TRUE)
      )
    }) |>
    arrange(desc(median_f1_img))

  return(combined)
}

k_check <- get_best(keyence_ns_dir)
cs_check <- get_best(chem_screen_ns_dir)
cbd_check <- get_best(cmd_ns_dir)

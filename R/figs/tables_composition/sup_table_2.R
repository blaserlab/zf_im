## Supplementary Table S2: U-Net training settings.
make_sup_table_2 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_unet_training_settings.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = combined_unet_settings_gt,
    stem = "sup_table_2_combined_unet_training_settings",
    formats = default_gt_formats
    )
}

make_sup_table_2()

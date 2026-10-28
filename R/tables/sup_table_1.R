## Supplementary Table S1: dataset characterization.
make_sup_table_1 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_dataset_characterization.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = gt_sup_ds_character_table,
    stem = "sup_table_1_ds_character_table",
    formats = default_gt_formats,
    wrap_values = TRUE
    )
}

make_sup_table_1()

## Supplementary Table S8: excluded Opera Phenix image reasons.
make_sup_table_8 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_cs_exclude_sum.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = chem_screen_exclude_reason_gt,
    stem = "sup_table_8_chem_screen_exclude_reason_gt",
    formats = default_gt_formats
    )
}

make_sup_table_8()

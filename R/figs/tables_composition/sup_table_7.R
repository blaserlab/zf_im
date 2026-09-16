## Supplementary Table S7: excluded Opera Phenix images by concentration.
make_sup_table_7 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_cs_exclude_sum.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = chem_screen_exclude_by_conc_gt,
    stem = "sup_table_7_chem_screen_exclude_by_conc_gt",
    formats = default_gt_formats
    )
}

make_sup_table_7()

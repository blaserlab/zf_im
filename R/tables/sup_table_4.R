## Supplementary Table S4: diameter-aware input rescaling.
make_sup_table_4 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_generalist_rescale_table.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = generalist_rescale_table,
    stem = "sup_table_4_generalist_rescale_table",
    formats = default_gt_formats
    )
}

make_sup_table_4()

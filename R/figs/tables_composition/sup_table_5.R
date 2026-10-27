## Supplementary Table S5: generalist model fine-tuning settings.
make_sup_table_5 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/tables_composition/sup_gen_train_hyperparam_table.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = gen_train_hyperparam_table,
    stem = "sup_table_5_generalist_hyperparam",
    formats = default_gt_formats
    )
}

make_sup_table_5()

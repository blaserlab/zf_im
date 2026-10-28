## Supplementary Table S9: training compute and resources.
make_sup_table_9 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_gpu_train_compute.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = runtime_component_summary_gt,
    stem = "sup_table_9_training_compute_summary_gt",
    formats = default_gt_formats
    )
}

make_sup_table_9()

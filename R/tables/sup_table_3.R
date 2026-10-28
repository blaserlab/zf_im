## Supplementary Table S3: generalist inference parameter grids.
make_sup_table_3 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/generalist_inference.R", local = TRUE)
    source("R/figs/staging/sup_generalist_inf.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = stardist_param_gt,
    stem = "sup_table_3a_stardist_inference_tested_parameters",
    formats = default_gt_formats,
    wrap_values = TRUE
  )

  save_table_outputs(
    gt_table = cellpose_param_gt,
    stem = "sup_table_3b_cellpose_sam_inference_tested_parameters",
    formats = default_gt_formats,
    wrap_values = TRUE
  )

  save_table_outputs(
    gt_table = microsam_param_gt,
    stem = "sup_table_3c_micro_sam_inference_tested_parameters",
    formats = default_gt_formats,
    wrap_values = TRUE
  )
}

make_sup_table_3()

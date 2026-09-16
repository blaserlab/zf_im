## Supplementary Table S10: single-image inference latency.
make_sup_table_10 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_latency_throughput_tbl.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = single_image_component_latency_gt,
    stem = "sup_table_10_sing_img_latency_inference_runtime_gt",
    formats = default_gt_formats
    )
}

make_sup_table_10()

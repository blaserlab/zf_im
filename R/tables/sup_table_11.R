## Supplementary Table S11: multi-image inference throughput.
make_sup_table_11 <- function(source_all_tables = TRUE) {
  source_all_tables <- TRUE

  if (source_all_tables) {
    source("R/figs/staging/sup_latency_throughput_tbl.R", local = TRUE)
  }

  save_table_outputs(
    gt_table = throughput_component_gt,
    stem = "sup_table_11_multi_img_throughput_inference_runtime_gt",
    formats = default_gt_formats
    )
}

make_sup_table_11()

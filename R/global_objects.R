# Objects consumed by more than one script in R/figs/staging/ (including
# cases where the originating script needs the object for its own figure
# *and* a sibling script needs it too). Sourced from R/globals.R, after the
# color/label maps and dataset-order vectors it depends on are defined there.
#
# plot_metrics_tbl, best_gen_sgl_img_latency_df, best_own_method_throughput,
# best_gen_throughput_df, cellpose_sam_res/stardist_res/ms_sam_res,
# met_summary_gen_swp, and own_met_summary are provided directly by the
# attached zfcht.cellcounter.datapkg (>= 0.0.0.9042) rather than computed
# here; see that package's inst/data-raw/plot_metrics_tbl.R,
# latency_throughput_best_runs.R, generalist_best_run_summaries.R, and
# gpu_cost_summaries.R for the derivation logic.

# ---- used by f1_across_variants_upd.R's deliverable plot and by
#      latency_sgl_img_f1_scatter.R (left as-is; see comment there) ----
#
# plot_metrics_tbl comes from the data package. variant_metrics_tbl_scale is
# an intermediate step toward plot_metrics_tbl in the data package's
# inst/data-raw/plot_metrics_tbl.R, but (unlike the other intermediates in
# that derivation) it is *also* consumed directly by
# gpu_combined_cost_barplot.R's generalist_f1_df -- missed in the original
# lineage review, since the pre-refactor global_objects.R's rm() call did not
# actually remove it. Recomputed here rather than added as a second data
# package export, since it's cheap and gen_comp_pw_full_img_met_df is already
# attached directly.
variant_metrics_tbl_scale <- gen_comp_pw_full_img_met_df |>
  dplyr::filter(variant %in% variants, method != "interhuman") |>
  dplyr::mutate(plot_variant = variant)

# ---- used by sup_latency_throughput_tbl.R's own tables and by
#      latency_sgl_img_f1_scatter.R (left as-is; see comment there) ----
#
# best_gen_sgl_img_latency_df, best_own_method_throughput, and
# best_gen_throughput_df come from the data package.

# ---- used by generalist_inference.R's own deliverable plot, and by
#      generalist_inf_best.R / sup_generalist_inf.R ----

inf_dataset_map <- c(
  keyence = "Keyence",
  chem_screen = "Opera Phenix\n(Cropped to CHT)"
)

inf_dataset_order <- names(inf_dataset_map)

# cellpose_sam_res, stardist_res, and ms_sam_res (the
# summarise_and_get_best_run_df() results for each generalist model's
# parameter sweep) come from the data package; only the small $summary_df
# extraction stays here since stardist_summary / cellpose_sam_summary /
# ms_summary are the names consumed downstream.
cellpose_sam_summary <- cellpose_sam_res$summary_df
stardist_summary <- stardist_res$summary_df
ms_summary <- ms_sam_res$summary_df

# ---- used by gpu_combined_cost_barplot.R's hspc_cost_summary ----
#
# met_summary_gen_swp and own_met_summary come from the data package.

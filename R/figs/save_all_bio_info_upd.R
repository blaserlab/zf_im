source("R/configs.R")

source_figs <- list.files(
  "R/figs/staging",
  pattern = "\\.R$",
  full.names = TRUE
)

purrr::walk(source_figs, ~ source(.x, local = .GlobalEnv))

composition_figs <- list.files(
  "R/figs/comp_bioinfo",
  pattern = "\\.R$",
  full.names = TRUE
)

purrr::walk(composition_figs, ~ source(.x, local = .GlobalEnv))

save_named_fig_objects(
  figs = composition_figs,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)

# output directories
figs_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_pdf/bioinfo_upd"
tables_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table/bioinfo_upd"
device <- "pdf"

fig_2_panel_path <- "R/figs/comp_bioinfo_upd/fig_2_panel.R"
fig_3_panel_path <- "R/figs/comp_bioinfo_upd/fig_3_panel.R"
fig_4_panel_path <- "R/figs/comp_bioinfo_upd/fig_4_panel.R"
fig_5_panel_path <- "R/figs/comp_bioinfo_upd/fig_5_panel.R"
fig_6_panel_path <- "R/figs/comp_bioinfo_upd/fig_6_panel.R"

sup_cht_train_path <- "R/figs/comp_bioinfo_upd/sup_cht_train.R"
sup_hspc_train_path <- "R/figs/comp_bioinfo_upd/sup_hspc_train.R"


figs = save_named_fig_objects(
  figs = fig_2_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 7
)

save_named_fig_objects(
  figs = fig_3_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 3.5
)

save_named_fig_objects(
  figs = fig_4_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 6
)

save_named_fig_objects(
  figs = fig_5_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 3,
  height = 6
)

save_named_fig_objects(
  figs = fig_6_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5.5
)

save_named_fig_objects(
  figs = sup_cht_train_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 2
)

save_named_fig_objects(
  figs = sup_hspc_train_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 5.2,
  height = 2
)

gt::gtsave(
  stardist_param_gt,
  file.path(tables_out,"stardist_inference_tested_parameters.docx")
)

gt::gtsave(
  cellpose_param_gt,
  file.path(tables_out, "cellpose_sam_inference_tested_parameters.pdf")
)

gt::gtsave(
  microsam_param_gt,
  file.path(tables_out, "micro_sam_inference_tested_parameters.docx")
)

gt::gtsave(
  stardist_param_gt,
  file.path(tables_out,"stardist_inference_tested_parameters.png")
)

gt::gtsave(
  cellpose_param_gt,
  file.path(tables_out, "cellpose_sam_inference_tested_parameters.docx")
)

gt::gtsave(
  cellpose_param_gt,
  file.path(tables_out, "cellpose_sam_inference_tested_parameters.png")
)

gt::gtsave(
  microsam_param_gt,
  file.path(tables_out, "micro_sam_inference_tested_parameters.png")
)

gt::gtsave(
  generalist_rescale_table,
  file.path(tables_out, "generalist_rescale_table.docx")
)

gt::gtsave(
  generalist_rescale_table,
  file.path(tables_out, "generalist_rescale_table.png")
)

gt::gtsave(
  gt_sup_ds_character_table,
  file.path(tables_out, "gt_sup_ds_character_table.png"),
  vwidth = 2400,
  zoom = 1,
  expand = 5
)

gt::gtsave(
  gt_sup_ds_character_table,
  file.path(tables_out, "gt_sup_ds_character_table.pdf"),
  vwidth = 2400,
  zoom = 1,
  expand = 5
)

gt::gtsave(
  sup_gt_generalist_hyperparam,
  file.path(tables_out, "sup_generalist_hyperparam.pdf"),
  vwidth = 672
)

gt::gtsave(
  sup_gt_generalist_hyperparam,
  file.path(tables_out, "sup_generalist_hyperparam.png"),
  vwidth = 672,
  zoom = 3
)

gt::gtsave(
  runtime_component_summary_gt,
  file.path(tables_out, "runtime_component_summary_gt.docx")
)

gt::gtsave(
  data = runtime_component_summary_gt,
  filename = file.path(tables_out, "runtime_component_summary_gt.png"),
  vwidth = 1185
)

gt::gtsave(
  runtime_component_summary_gt,
  file.path(tables_out, "single_image_component_latency_gt.docx")
)

gt::gtsave(
  data = runtime_component_summary_gt,
  filename = file.path(tables_out, "single_image_component_latency_gt.png"),
  vwidth = 1185
)

gt::gtsave(
  runtime_component_summary_gt,
  file.path(tables_out, "throughput_component_gt.docx")
)

gt::gtsave(
  data = runtime_component_summary_gt,
  filename = file.path(tables_out, "throughput_component_gt.png"),
  vwidth = 1185
)

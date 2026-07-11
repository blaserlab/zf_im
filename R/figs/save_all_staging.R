source("R/configs.R")

source_figs <- list.files(
  "R/figs/staging",
  pattern = "\\.R$",
  full.names = TRUE
)

purrr::walk(source_figs, ~ source(.x, local = .GlobalEnv))

composition_figs <- list.files(
  "R/figs/composition",
  pattern = "\\.R$",
  full.names = TRUE
)

purrr::walk(composition_figs, ~ source(.x, local = .GlobalEnv))

# output directories
figs_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_pdf"
tables_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table"
device <- "pdf"

save_named_fig_objects(
  figs = composition_figs,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)

fig_1_panel_path <- "R/figs/composition/fig_1_panel.R"
fig_2_panel_path <- "R/figs/composition/fig_2_panel.R"
fig_3_panel_path <- "R/figs/composition/fig_3_panel.R"
fig_4_panel_path <- "R/figs/composition/fig_4_panel.R"

save_named_fig_objects(
  figs = fig_1_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 5.5,
  height = 2.5
)

figs = save_named_fig_objects(
  figs = fig_2_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 8.5,
  height = 8.5
)

save_named_fig_objects(
  figs = fig_3_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 8,
  height = 5
)

save_named_fig_objects(
  figs = fig_4_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7.5,
  height = 4
)


gt::gtsave(
  stardist_param_gt,
  file.path(tables_out,"stardist_inference_tested_parameters.pdf")
)

gt::gtsave(
  cellpose_param_gt,
  file.path(tables_out, "cellpose_sam_inference_tested_parameters.pdf")
)

gt::gtsave(
  microsam_param_gt,
  file.path(tables_out, "micro_sam_inference_tested_parameters.pdf")
)

gt::gtsave(
  stardist_param_gt,
  file.path(tables_out,"stardist_inference_tested_parameters.png")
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
  file.path(tables_out, "generalist_rescale_table.png")
)

gt::gtsave(
  generalist_rescale_table,
  file.path(tables_out, "generalist_rescale_table.pdf")
)




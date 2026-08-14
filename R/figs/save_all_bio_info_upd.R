source(here::here("R", "figs", "helper_fxns", "source_staging.R"))
source(here::here("R", "figs", "helper_fxns", "gt_helper.R"))

source_figs <- source_staging_figures(
  source_first = c(
    "by_n_train_gfp_uw.R",
    "f1_across_variants_upd.R",
    "generalist_inference.R",
    "gpu_cost_f1_scatter.R",
    "sup_latency_throughput_tbl.R"
    ),
  exclude = c(
    "gen_train_hyperparam_table.R",
    "unet_params_tex_table.R"
    ),
  envir = .GlobalEnv
)
composition_figs <- list.files(
  "R/figs/comp_bioinfo_upd",
  pattern = "\\.R$",
  full.names = TRUE
)

purrr::walk(composition_figs, ~ source(.x, local = .GlobalEnv))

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

## figure 2
figs = save_named_fig_objects(
  figs = fig_2_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 7
)

## figure 3
save_named_fig_objects(
  figs = fig_3_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 3.5
)

## figure 4
save_named_fig_objects(
  figs = fig_4_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 6
)

## figure 5
save_named_fig_objects(
  figs = fig_5_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 3,
  height = 6
)

## figure 6
save_named_fig_objects(
  figs = fig_6_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)

## supplemental  figure 1: cht-preproc
save_named_fig_objects(
  figs = sup_cht_train_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 4
)

## supplemental figure 2: hspc semantic segmenation loss selection and instance-
## reconstruction validation
save_named_fig_objects(
  figs = sup_hspc_train_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)


## sup methods table 1
## dataset-characterization tables

dataset_export_args <- list(
  png = list(
    vwidth = 2400,
    zoom = 1,
    expand = 5
  ),
  pdf = list(
    vwidth = 2400,
    zoom = 1,
    expand = 5
  )
)

save_gt_outputs(
  data = gt_sup_ds_character_table,
  stem = "gt_sup_ds_character_table",
  formats = default_gt_formats,
  format_args = dataset_export_args
)

## Supplementary Table S2.
## U-Net training settings for CHT localization + HSPC seg models
save_gt_outputs(
  data = combined_unet_settings_gt,
  stem = "combined_unet_training_settings",
  formats = default_gt_formats
)

## Supplementary Table S3. Generalist model inference hyperparameter grids and
## image-set-specific rescaling factors.
save_table_outputs(
  table_data = stardist_param_gt,
  stem = "stardist_inference_tested_parameters",
)

save_gt_outputs(
  data = cellpose_param_gt,
  stem = "cellpose_sam_inference_tested_parameters",
  formats = default_gt_formats
)

save_gt_outputs(
  data = microsam_param_gt,
  stem = "micro_sam_inference_tested_parameters",
  formats = default_gt_formats
)

save_gt_outputs(
  data = generalist_rescale_table,
  stem = "generalist_rescale_table",
  formats = default_gt_formats
)


## sup methods s6
## UW dataset characterization
save_gt_outputs(
  data = uw_sup_ds_character_table,
  stem = "uw_sup_ds_character_table",
  formats = default_gt_formats,
  format_args = dataset_export_args
)

## Generalist-model hyperparameters
save_gt_outputs(
  data = sup_gt_generalist_hyperparam,
  stem = "sup_generalist_hyperparam",
  formats = default_gt_formats,
  format_args = list(
    pdf = list(
      vwidth = 672
    ),
    png = list(
      vwidth = 672,
      zoom = 3
    )
  )
)

## runtime tables
runtime_export_args <- list(
  png = list(
    vwidth = 1185
  )
)

save_gt_outputs(
  data = runtime_component_summary_gt,
  stem = "runtime_component_summary_gt",
  formats = default_gt_formats,
  format_args = runtime_export_args
)

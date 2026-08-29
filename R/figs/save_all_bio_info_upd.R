source(here::here("R", "figs", "helper_fxns", "source_staging.R"))
source(here::here("R", "figs", "helper_fxns", "source_gt_helper.R"))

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

## supplemental figure 1: cht-preproc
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


## Supplementary Table S1.
## dataset-characterization tables
save_table_outputs(
  gt_table = gt_sup_ds_character_table,
  stem = "sup_table_1_ds_character_table",
  formats = default_gt_formats,
  wrap_values = TRUE
  )

## Supplementary Table S2.
## U-Net training settings for CHT localization + HSPC seg models
save_table_outputs(
  gt_table = combined_unet_settings_gt,
  stem = "sup_table_2_combined_unet_training_settings",
  formats = default_gt_formats
)

## Supplementary Table S3. Generalist model inference hyperparameter grids and
## image-set-specific rescaling factors.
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

## Supplementary (Methods) Table S4. Diameter-aware input rescaling used
## for generalist model benchmarking
save_table_outputs(
  gt_table = generalist_rescale_table,
  stem = "sup_table_4_generalist_rescale_table",
  formats = default_gt_formats
)

## Supplementary (Methods) Table S5. Generalist model fine-tuning settings
save_table_outputs(
  gt_table = gen_train_hyperparam_table,
  stem = "sup_table_5_generalist_hyperparam",
  formats = default_gt_formats
)

## Supplementary Table S6. External microscopy datasets used in the CLIP image-domain comparison
## this is an Excel sheet created externally!!

## Supplementary Table S7. (Results) Excluded Opera Phenix by Concentration
save_table_outputs(
  gt_table = chem_screen_exclude_by_conc_gt,
  stem = "sup_table_6_chem_screen_exclude_by_conc_gt",
  formats = default_gt_formats
)

## Supplementary Table S8. (Results) Excluded Opera Phenix Reasoning
save_table_outputs(
  gt_table = chem_screen_exclude_reason_gt,
  stem = "sup_table_7_chem_screen_exclude_reason_gt",
  formats = default_gt_formats
)


## Supplementary Table S9. (Results) Training compute and resources
save_table_outputs(
  gt_table = runtime_component_summary_gt,
  stem = "sup_table_9_training_compute_summary_gt",
  formats = default_gt_formats
)

## Supplementary Table S10. (Results) Single image inference latency runtime / compute reporting
save_table_outputs(
  gt_table = single_image_component_latency_gt,
  stem = "sup_table_10_sing_img_latency_inference_runtime_gt",
  formats = default_gt_formats
)

## Supplementary Table S11. (Results) Multi-Img inference throughput runtime / compute reporting
## Note: Only for U-Net based + CellposeSAM since other models inference functions only
## supported one image at a time
save_table_outputs(
  gt_table = throughput_component_gt,
  stem = "sup_table_11_multi_img_throughput_inference_runtime_gt",
  formats = default_gt_formats
)

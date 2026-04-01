## works

BASE_DIR = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence"
CPSAM_DIR = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/TEST_gen_model_sweep/full_img/keyence/cellpose_sam_50pct"
delta_specs <- tibble::tribble(
  ~method,        ~dataset,       ~variant,     ~df,                  ~filter_fps,
  "stardist", "keyence",  "original",  file.path(BASE_DIR, "stardist_50pct","val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03232026_ap_metrics.csv"),  FALSE,
  "stardist", "keyence",  "cht", file.path(BASE_DIR, "stardist_75pct","val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03232026_ap_metrics.csv"),  FALSE,
  "stardist",    "keyence",  "patchwise",  file.path(BASE_DIR, "stardist_100pct","val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03242026_ap_metrics.csv"),   FALSE,
  "cellpose_sam", "keyence",  "original",  file.path(CPSAM_DIR, "cpsam_032526_lr5e-05_ft0.4_ct-0.5", "validation_results_032526.csv"),  FALSE,
  "cellpose_sam", "keyence",  "cht", file.path(CPSAM_DIR, "cpsam_032526_lr5e-05_ft1.0_ct0.0", "validation_results_032526.csv"),  FALSE,
  "cellpose_sam",    "keyence",  "patchwise",  file.path(CPSAM_DIR, "cpsam_032526_lr5e-05_ft0.7_ct-1.0","validation_results_032526.csv"),   FALSE
  )
SCRATCH_delta_f1 <- plot_delta_from_spec(
  specs = delta_specs,
  threshold = 0.5
)

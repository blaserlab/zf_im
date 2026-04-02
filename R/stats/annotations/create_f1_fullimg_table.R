# Temporary to create table for Dr. Blaser
dir.create(
  "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/flat_f1_tables",
  recursive = TRUE,
  showWarnings = FALSE
)

key_full_img_specs <- tibble::tribble(
  ~method,    ~dataset,    ~df,                                                                                                                         ~filter_fps,
  "cellpose_sam", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/cellpose_sam_noscale/cpsam_040126_lr5e-05_ft0.7_ct-1.0/validation_results_040126.csv", FALSE,
  "stardist", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/stardist_noscale/stardist_validation_04022026_inst_metrics.csv", FALSE,
  "micro_sam", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/micro_sam_noscale/microsam_validation_04012026_inst_metrics.csv", FALSE,
  "cellpose_sam", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/chem_screen/cellpose_sam_noscale/cpsam_040126_lr5e-05_ft0.4_ct-0.5/validation_results_040126.csv", FALSE,
  "stardist", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/chem_screen/stardist_noscale/stardist_validation_04022026_inst_metrics.csv", FALSE,
  "micro_sam", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/chem_screen/micro_sam_noscale/microsam_validation_04022026_inst_metrics.csv", FALSE,
  "interhuman", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_10122024_20x_counted/inter_human_agreement_results/interagreement_annika_chemscreen_02162026_10_12_2024.csv", FALSE,
  "interhuman", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_06172024/inter_human_agreement_results/interagreement_annika_keyence_02162026_06172024.csv", FALSE,
)

f1_comp_fullimg_alt_full_table <-  plot_from_spec(
  key_full_img_specs,
  threshold = 0.5,
  metrics = c("f1", "recall", "ap"),
  return_table = TRUE
  )



save(f1_comp_fullimg_alt_full_table, file = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/flat_f1_tables/full_img_no_rescale.rda")

## works

## CHANGE_ME these need to be loaded in as objects and df will simply support df
## this will reflect all of the models -- need more GPU support + time to run
## VALUES WILL BE HIGHER AFTER RERUN DUE TO IMPROVEMENTS IN GEN COMP DATA PROC

key_full_img_specs <- tibble::tribble(
  ~method,    ~dataset,    ~df,                                                                                                                         ~filter_fps,
  "cellpose_sam", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/keyence_comb_temp/crop_and_rotated/validation/validation_cellcounts_cellpose_sam.csv", FALSE,
  "stardist", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/stardist/val_stardist_vers_fluo_finetune_start_vit_b_lm_11042025_ap_metrics.csv", FALSE,
  "micro_sam", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/micro_sam/val_start_vit_b_lm_11042025_ap_metrics.csv", FALSE,
  "interhuman", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_06172024/inter_human_agreement_results/interagreement_annika_keyence_02162026_06172024.csv", FALSE,
  "interhuman", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_06172024/inter_human_agreement_results/interagreement_annika_keyence_02162026_06172024.csv", FALSE,

  )

f1_comp_fullimg <-  plot_from_spec(
  key_full_img_specs,
  threshold = 0.5,
  metrics = c("f1", "recall", "ap")) +
  ylab("Metric") +
  xlab("Keyence Image Set") +
  theme(strip.text.y = element_blank(),
        legend.position = "none")

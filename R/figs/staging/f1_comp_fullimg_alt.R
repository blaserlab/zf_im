## works

## This reflects running the full images w/ no resizing for any of the models
## Really poor performance, as seen in plot
## Scaling up to 50% helps drastically for Stardist training which can be seen by the
## plot that can be made below named `stardist_50_pct_f1`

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

f1_comp_fullimg_alt <-  plot_from_spec(
  key_full_img_specs,
  threshold = 0.5,
  metrics = c("f1")) +
  ylab("Metric") +
  theme(strip.text.y = element_blank(),
        legend.position = "none")


sd_50_pct_spec <- tibble::tribble(
  ~method,    ~dataset,    ~df,                                                                                                                         ~filter_fps,
  "interhuman", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_10122024_20x_counted/inter_human_agreement_results/interagreement_annika_chemscreen_02162026_10_12_2024.csv", FALSE,
  "interhuman", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_06172024/inter_human_agreement_results/interagreement_annika_keyence_02162026_06172024.csv", FALSE,
  "stardist_noscale", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/stardist_noscale/stardist_validation_04022026_inst_metrics.csv", FALSE,
  "stardist_noscale", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/chem_screen/stardist_noscale/stardist_validation_04022026_inst_metrics.csv", FALSE,
  "stardist_50", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/stardist_50pct/val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03232026_ap_metrics.csv", FALSE,
  "stardist_75", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/stardist_75pct/val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03232026_ap_metrics.csv", FALSE,
  "stardist_100", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence/stardist_100pct/val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03242026_ap_metrics.csv", FALSE,
  "stardist_50", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/chem_screen/stardist_50pct/val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03272026_ap_metrics.csv", FALSE,
)

stardist_50_pct_f1 <-  plot_from_spec(
  sd_50_pct_spec,
  threshold = 0.5,
  metrics = c("f1")) +
  ylab("Metric") +
  theme(strip.text.y = element_blank(),
        legend.position = "none")


## works
## moved the source line to configs so it just gets triggered when you source configs.R
## also use relative file paths whenever possible

## CHANGE_ME these need to be loaded in as objects and df will simply support df
## from package but right now this is not the most updated data so it is our current
## best reflection

all_specs <- tibble::tribble(
  ~method,    ~dataset,    ~df,                                                                                                                         ~filter_fps,
  "combined",  "combined", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/comb_all_stch/crop_and_rotated/hspcs__stdgreyconv_cellcounts_02_11_2026.csv",    TRUE,
  "cellpose_sam", "combined", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/comb_all_stch/crop_and_rotated/validation_cellpose_sam_cellcounts_02_10_2026.csv", FALSE,
  "stardist", "combined", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/comb_all_stch/crop_and_rotated/validation_stardist_cellcounts_02_10_2026.csv", FALSE,
  "micro_sam", "combined", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/comb_all_stch/crop_and_rotated/validation_micro_sam_cellcounts_02_10_2026.csv", FALSE,
  "chem_screen",  "chem_screen","~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/chemscreen_loop_complete/pick_redXnormalize_originalX0.0001/crop_and_rotated/crop_and_rotated_cellcounts_01_20_2026.csv",    TRUE,
  "cellpose_sam", "chem_screen","~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/chemscreen_loop_complete/stdgreyconvXnormalize_originalX0.00003/crop_and_rotated/chem_screen_cpsam_cellcounts_01_23_2026.csv", FALSE,
  "stardist",     "chem_screen","~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/chemscreen_loop_complete/stdgreyconvXnormalize_originalX0.00003/crop_and_rotated/stardist_cellcounts_01_22_2026.csv", FALSE,
  "keyence", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/mip_keyence_loop_complete/originalX3e-4Xpick_red/crop_and_rotated/crop_and_rotated_cellcounts_01_18_2026.csv",    TRUE,
  "cellpose_sam", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/mip_keyence_loop_complete/normalize_originalX3e-4Xpick_red/crop_and_rotated/keyence_cpsam_cellcounts_01_23_2026.csv", FALSE,
  "stardist", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/mip_keyence_loop_complete/normalize_originalX3e-4Xpick_red/crop_and_rotated/stardist_cellcounts_01_21_2026.csv", FALSE,
  "micro_sam", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/temporary_test_dir/mip_keyence_loop_complete/normalize_originalX3e-4Xpick_red/crop_and_rotated/microsam_cellcounts_01_21_2026.csv", FALSE,
  "interhuman", "chem_screen", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_10122024_20x_counted/inter_human_agreement_results/interagreement_annika_chemscreen_02162026_10_12_2024.csv", FALSE,
  "interhuman", "keyence", "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/second_annot_images/AC_annotated_06172024/inter_human_agreement_results/interagreement_annika_keyence_02162026_06172024.csv", FALSE,
)

f1_all <-  plot_from_spec(
  all_specs,
  threshold = 0.5,
  metrics = c("f1"))

f1_comp_patchwise <- f1_all + ylab("Per-Image F1") +
  theme(strip.text.y = element_blank(),
        legend.position = "none")

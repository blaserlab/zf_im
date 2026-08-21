
full_pipeline_validation_inst_metrics |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
      )
      ) |>
      group_by(dataset, dataset_source) |>
      summarize(mean_f1 = mean(f1),
                n = n())

full_img_ns_met_df |>
  filter(method == "interhuman") |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
    )
    )|>
  group_by(dataset, dataset_source) |>
  summarize(mean_f1 = mean(f1),
            n = n())

full_pipeline_validation_inst_metrics |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
    )
  ) |>
  group_by(dataset, dataset_source) |>
  summarize(median_f1 = median(f1),
            n = n())

full_img_ns_met_df |>
  filter(method == "interhuman") |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
    )
  )|>
  group_by(dataset, dataset_source) |>
  summarize(median_f1 = median(f1),
            n = n())

ih <- full_img_ns_met_df |>
  filter(method == "interhuman")


missing_df <- full_pipeline_validation_inst_metrics$root_name[
  !(full_pipeline_validation_inst_metrics$root_name %in% ih$root_name),
]

other_variant_summary <- gen_comp_pw_full_img_met_df |>
  filter(!method %in% c("interhuman", "keyence") & (abs(threshold) - 0.5 < 0.001)) |>
  mutate(
    dataset_source = case_when(
      root_name %in% k_val_roots  ~ "keyence",
      root_name %in% cs_val_roots ~ "chem_screen",
      TRUE ~ NA_character_
    )
  )|>
  group_by(dataset, dataset_source, variant, method) |>
  summarize(mean_f1 = mean(f1),
            n = n())

full_pipeline_validation_inst_metrics

combined_test <- own_hspc_metrics_all |>
  filter(str_detect(ap_metrics_csv, "combined/updated_hspc_aug_sweep/combined__combo_003")) |>
  slice_max(test_dc, n = 5)




CHOSEN_CUTOFF <- 2048

cs_sum <- own_dbs_image_simplemetrics_df |>
  filter(seg_and_json == TRUE) |>
  mutate(max_hw = pmax(height, width)) |>
  filter(img_type == "chem_screen") |>
  summarise(
    p50 = quantile(max_hw, 0.50, na.rm = TRUE),
    p75 = quantile(max_hw, 0.75, na.rm = TRUE),
    p80 = quantile(max_hw, 0.80, na.rm = TRUE),
    p85 = quantile(max_hw, 0.85, na.rm = TRUE),
    p90 = quantile(max_hw, 0.90, na.rm = TRUE),
    p95 = quantile(max_hw, 0.95, na.rm = TRUE),
    p99 = quantile(max_hw, 0.99, na.rm = TRUE)
  ) %>%
  mutate(across(everything(), ~ ceiling(.x / 16) * 16))

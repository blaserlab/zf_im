qc_retention <- chem_screen_excluded_imgs |>
  mutate(
    treatment = as.character(treatment),
    concentration = as.numeric(concentration),
    usable = as.logical(usable)
  ) |>
  group_by(treatment, concentration) |>
  summarise(
    n_total = n(),
    n_used = sum(usable %in% TRUE, na.rm = TRUE),
    n_unused = sum(usable %in% FALSE, na.rm = TRUE),
    pct_unused = 100 * n_unused / n_total,
    .groups = "drop"
  ) |>
  mutate(
    label = paste0(
      n_used, "/", n_total,
      "\n",
      n_unused, " excl."
    )
  ) |> ggplot(aes(x = factor(concentration, levels = sort(unique(concentration))), y = treatment, fill = pct_unused
  )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = label),
    size = 2.7,
    lineheight = 0.9
  ) +
  scale_fill_gradient(
    low = "white",
    high = "darkblue",
    limits = c(0, 100),
    labels = function(x) paste0(x, "%"),
    name = "Excluded\nimages"
  ) +
  labs(
    x = "Concentration",
    y = "Treatment"
  )

qc_df_grouped <- chem_screen_excluded_imgs |>
  dplyr::mutate(
    note_clean = dplyr::if_else(
      is.na(note),
      NA_character_,
      trimws(as.character(note))
    ),
    note_group = dplyr::case_when(
      usable %in% TRUE ~ "Used / retained",

      usable %in% FALSE & (is.na(note_clean) | note_clean == "" | note_clean == "NA") ~
        "No annotated reason",

      note_clean == "blank" ~
        "Blank",

      note_clean == "dead" ~
        "Dead",

      note_clean %in% c(
        "orientation",
        "yolk-focused",
        "orientation/yolk-focused"
      ) ~
        "CHT not avail: orientation/focus",

      note_clean == "partial CHT" ~
        "Partial CHT",

      note_clean == "auto-fluorescence" ~
        "Autofluorescence",

      note_clean == "fragmented image" ~
        "Fragmented image",

      note_clean == "poor segmentation" ~
        "Segmentation failure",

      TRUE ~ note_clean
    ),
    note_group = factor(
      note_group,
      levels = c(
        "No annotated reason",
        "Blank",
        "Dead",
        "CHT not avail: orientation/focus",
        "Partial CHT",
        "Autofluorescence",
        "Fragmented image",
        "Segmentation failure"
      )
    )
  )

cs_exclude_reason_tbl <- qc_df_grouped |>
  dplyr::filter(usable %in% FALSE) |>
  dplyr::count(treatment, note_group, name = "n", .drop = FALSE) |>
  tidyr::pivot_wider(
    names_from = note_group,
    values_from = n,
    values_fill = 0
  )

cs_exclude_reason_gt <- cs_exclude_reason_tbl |>
  dplyr::mutate(
    total_excluded = rowSums(
      dplyr::across(where(is.numeric)),
      na.rm = TRUE
    )
  ) |>
  dplyr::relocate(total_excluded, .after = treatment) |>
  gt::gt(rowname_col = "treatment") |>
  gt::tab_stubhead(label = "Treatment") |>
  gt::cols_label(
    total_excluded = "Total excluded"
  )

cs_exclude_reason_gt

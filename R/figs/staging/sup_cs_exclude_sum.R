main <- function() {
  qc_retention_table_df <- chem_screen_excluded_imgs |>
    dplyr::mutate(
      treatment = as.character(treatment),
      concentration = as.numeric(concentration),
      usable = as.logical(usable)
    ) |>
    dplyr::group_by(treatment, concentration) |>
    dplyr::summarise(
      total = dplyr::n(),
      retained = sum(usable %in% TRUE),
      excluded = sum(usable %in% FALSE),
      excluded_percent = 100 * excluded / total,
      .groups = "drop"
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

  chem_screen_exclude_by_conc_gt <- qc_retention_table_df |>
    gt::gt() |>
    gt::cols_label(
      treatment = "Treatment",
      concentration = "Concentration",
      total = "Total",
      retained = "Retained",
      excluded = "Excluded",
      excluded_percent = "Excluded (%)"
    ) |>
    gt::fmt_number(
      columns = excluded_percent,
      decimals = 1
    )

  cs_exclude_reason_tbl <- qc_df_grouped |>
    dplyr::filter(usable %in% FALSE) |>
    dplyr::count(treatment, note_group, name = "n", .drop = FALSE) |>
    tidyr::pivot_wider(
      names_from = note_group,
      values_from = n,
      values_fill = 0
    )

  chem_screen_exclude_reason_gt <- cs_exclude_reason_tbl |>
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

  return(list(
    chem_screen_exclude_by_conc_gt = chem_screen_exclude_by_conc_gt,
    chem_screen_exclude_reason_gt = chem_screen_exclude_reason_gt
  ))
}

list2env(main(), environment())

rm(main)

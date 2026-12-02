main <- function() {
  generalist_rescale_table <- gen_tab %>%
    gt::gt(rowname_col = "Input") %>%
    gt::tab_spanner("Keyence", columns = starts_with("Keyence")) %>%
    gt::tab_spanner("Opera Phenix", columns = starts_with("Chem")) %>%
    gt::tab_spanner("Combined", columns = starts_with("Combined")) %>%
    gt::cols_label_with(
      fn = \(x) sub(".*_", "", x)
    ) |>
    gt::tab_style(
      style = gt::cell_fill("#E41A1C"),
      locations = gt::cells_column_spanners("Keyence")
    ) |>
    gt::tab_style(
      style = gt::cell_fill("#B8860B"),
      locations = gt::cells_column_spanners("Opera Phenix")
    ) |>
    gt::tab_style(
      style = gt::cell_fill("#CC79A7"),
      locations = gt::cells_column_spanners("Combined")
    )

  return(generalist_rescale_table)
}

generalist_rescale_table <- main()

rm(main)

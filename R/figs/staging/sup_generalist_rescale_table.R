# gen_tab's local tribble() definition was accidentally deleted from this
# script in commit 572df2d ("after dr. blaser revision figure change"), while
# only the "Chem Screen" -> "Opera Phenix" label rename below survived. It is
# not recreated here: gen_tab is already provided by the attached
# zfcht.cellcounter.datapkg (data/gen_tab.rda, built by
# inst/data-raw/create_gen_tab.R) with matching values -- it was simply
# undocumented there (see R/data.R TODO in that package).
generalist_rescale_table <- gen_tab %>%
  gt(rowname_col = "Input") %>%
  tab_spanner("Keyence", columns = starts_with("Keyence")) %>%
  tab_spanner("Opera Phenix", columns = starts_with("Chem")) %>%
  tab_spanner("Combined", columns = starts_with("Combined")) %>%
  cols_label_with(
    fn = \(x) sub(".*_", "", x)
  ) %>%
  tab_style(
    style = cell_fill("#E41A1C"),
    locations = cells_column_spanners("Keyence")
  ) %>%
  tab_style(
    style = cell_fill("#B8860B"),
    locations = cells_column_spanners("Opera Phenix")
  ) %>%
  tab_style(
    style = cell_fill("#CC79A7"),
    locations = cells_column_spanners("Combined")
  )


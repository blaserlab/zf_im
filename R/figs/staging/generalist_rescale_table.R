library(gt)
library(tibble)

gen_tab <- tribble(
  ~Input, ~Keyence_StarDist, ~Keyence_mcSAM, ~Keyence_CpSAM,
  ~Chem_StarDist, ~Chem_mcSAM, ~Chem_CpSAM,
  ~Combined_StarDist, ~Combined_mcSAM, ~Combined_CpSAM,

  "Full Img",  "50% / 15", "50% / 15", "50% / 15", "50% / 11", "33% / 10", "33% / 10", "50% / 11", "33% / 10", "33% / 10",
  "CHT",       "50% / 15", "50% / 15", "50% / 15", "50% / 11", "33% / 10", "33% / 10", "50% / 11", "33% / 10", "33% / 10",
  "CHT+Patch", "75% / 17", "8x / 24",  "8x / 24",  "75% / 17", "8x / 24",  "8x / 24",  "75% / 17", "8x / 24",  "8x / 24"
)

generalist_rescale_table <- gen_tab %>%
  gt(rowname_col = "Input") %>%
  tab_spanner("Keyence", columns = starts_with("Keyence")) %>%
  tab_spanner("Chem Screen", columns = starts_with("Chem")) %>%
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
    locations = cells_column_spanners("Chem Screen")
  ) %>%
  tab_style(
    style = cell_fill("#CC79A7"),
    locations = cells_column_spanners("Combined")
  )


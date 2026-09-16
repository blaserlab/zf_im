## source dependencies if have not also
# not default cuz slow
source(here::here("R", "dependencies.R"))
source(here::here("R", "configs.R"))
source(here::here("R", "figs", "helper_fxns", "source_gt_helper.R"))
source(here::here("R", "figs", "helper_fxns", "mysave.R"))

local({

composition_figs <- list.files(
  "R/figs/figs_composition",
  pattern = "\\.R$",
  full.names = TRUE
)

for (composition_file in composition_figs) {
  sys.source(
    composition_file,
    envir = new.env(parent = environment())
  )
}

# Supplementary Table S6 is an externally maintained Excel workbook.
table_compositions <- fs::path(
  "R",
  "figs",
  "tables_composition",
  c(
    "sup_table_1.R",
    "sup_table_2.R",
    "sup_table_3.R",
    "sup_table_4.R",
    "sup_table_5.R",
    "sup_table_7.R",
    "sup_table_8.R",
    "sup_table_9.R",
    "sup_table_10.R",
    "sup_table_11.R"
  )
)

for (composition_file in table_compositions) {
  sys.source(
    composition_file,
    envir = new.env(parent = environment())
  )
}
})

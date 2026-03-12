source("R/configs.R")

source_figs <- list.files(
  "R/figs/staging",
  pattern = "\\.R$",
  full.names = TRUE
)

purrr::walk(source_figs, ~ source(.x, local = .GlobalEnv))

composition_figs <- list.files(
  "R/figs/composition",
  pattern = "\\.R$",
  full.names = TRUE
)

save_named_fig_objects(
  figs = composition_figs,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)

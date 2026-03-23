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

purrr::walk(composition_figs, ~ source(.x, local = .GlobalEnv))

save_named_fig_objects(
  figs = composition_figs,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)

fig_1_panel_path <- "R/figs/composition/fig_1_panel.R"
fig_2_panel_path <- "R/figs/composition/fig_2_panel.R"

save_named_fig_objects(
  figs = fig_1_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 5
)

save_named_fig_objects(
  figs = fig_2_panel_path,
  outpath = figs_out,
  envir = .GlobalEnv,
  device = device,
  width = 7,
  height = 3
)

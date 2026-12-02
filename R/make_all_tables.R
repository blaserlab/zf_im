fs::dir_ls(here::here("R", "tables")) |>
  as_tibble() |>
  filter(str_detect(value, "sup_table_[:digit:]*")) |>
  pull(value) |>
  walk(.f = ~source(.x, local = TRUE))

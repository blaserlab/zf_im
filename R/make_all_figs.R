walk(fs::dir_ls(here::here("R", "figs", "composition")),
     .f = ~source(.x, local = TRUE))

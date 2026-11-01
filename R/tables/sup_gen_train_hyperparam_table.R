
gen_train_hyperparam_table <- gen_train_hyperparam_table_df |>
  gt() |>
  fmt_markdown(columns = everything()) |>
  tab_options(
    table.width = px(672),   # 7 inches at 96 dpi
    table.font.size = px(8),
    data_row.padding = px(3),
    column_labels.padding = px(4)
  )

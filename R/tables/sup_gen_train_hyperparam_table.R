
gen_train_hyperparam_table <- gen_train_hyperparam_table_df |>
  gt::gt() |>
  gt::fmt_markdown(columns = everything()) |>
  gt::tab_options(
    table.width = gt::px(672),   # 7 inches at 96 dpi
    table.font.size = gt::px(8),
    data_row.padding = gt::px(3),
    column_labels.padding = gt::px(4)
  )

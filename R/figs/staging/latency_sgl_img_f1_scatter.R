main <- function() {
  # helpers (each used in several places below) -----------------------------

  snake_case <- function(x) {
    as.character(x) |> tolower() |> trimws() |>
      gsub("[^a-z0-9]+", "_", x = _) |> gsub("(^_+|_+$)", "", x = _)
  }

  normalize_strategy_name <- function(x) {
    x_norm <- snake_case(x)

    case_when(
      x_norm %in% c("microsam", "micro_sam") ~ "micro_sam",
      x_norm %in% c("cellposesam", "cellpose_sam", "cp_sam") ~ "cellpose_sam",
      x_norm %in% c("stardist", "star_dist") ~ "stardist",
      x_norm %in% c("own_method", "unet", "u_net", "u_net_pipeline") ~ "own_method",
      x_norm %in% c("interhuman", "inter_human") ~ "interhuman",
      .default = x_norm
    )
  }

  normalize_input_type <- function(x) {
    x_norm <- snake_case(x)

    case_when(
      x_norm %in% c("full_img", "full_image") ~ "full_img",
      x_norm %in% c("cht", "cht_crop", "crop_by_cht") ~ "cht_crop",
      x_norm %in% c("patches", "patchwise", "cht_patch", "cht_patches") ~ "patchwise",
      x_norm %in% c("own_method", "unet", "u_net") ~ "patchwise",
      .default = x_norm
    )
  }

  # data processing ---------------------------------------------------------

  latency_dataset_order <- c("keyence", "chem_screen", "combined")

  # Method labels: latency-specific labels take precedence over the shared map
  # (named-vector lookup returns the first match).
  latency_method_labels <- c(
    own_method = "U-Net Pipeline", stardist = "StarDist",
    cellpose_sam = "Cellpose-SAM", micro_sam = "microSAM",
    method_label_map
  )

  # Generalists: best (minimum) single-image HSPC latency per input type, plus the
  # U-Net CHT setup cost where the input type requires it.
  gen_latency_df <- best_gen_sgl_img_latency_df |>
    ungroup() |>
    mutate(
      dataset_name = as.character(dataset_name),
      strategy = normalize_strategy_name(strategy),
      input_type = normalize_input_type(input_scope),
      latency_ms = suppressWarnings(as.numeric(ms_per_full_img_equiv))
    ) |>
    filter(
      dataset_name %in% latency_dataset_order,
      !strategy %in% c("own_method", "interhuman"),
      input_type %in% input_type_order,
      !is.na(latency_ms)
    ) |>
    summarise(hspc_ms = min(latency_ms), .by = c(dataset_name, strategy, input_type)) |>
    left_join(select(own_latency_wide, dataset_name, cht_ms, prep_ms), by = "dataset_name") |>
    mutate(
      cht_ms = if_else(input_type %in% c("cht_crop", "patchwise"), cht_ms, 0),
      prep_ms = if_else(input_type == "patchwise", prep_ms, 0)
    )

  latency_df <- own_latency_wide |>
    transmute(
      dataset_name, strategy = "own_method", input_type = "patchwise",
      cht_ms, prep_ms, hspc_ms
    ) |>
    bind_rows(gen_latency_df) |>
    mutate(
      across(c(cht_ms, prep_ms, hspc_ms), \(x) replace_na(x, 0)),
      workflow_latency_s = (cht_ms + prep_ms + hspc_ms) / 1000
    )

  f1_df <- plot_metrics_tbl |>
    mutate(
      dataset_name = as.character(dataset),
      strategy = if_else(
        plot_variant == "own_method", "own_method", normalize_strategy_name(method)
      ),
      input_type = normalize_input_type(plot_variant),
      f1 = suppressWarnings(as.numeric(f1))
    ) |>
    filter(
      dataset_name %in% latency_dataset_order,
      strategy != "interhuman",
      plot_variant != "no_scale",
      input_type %in% input_type_order,
      !is.na(f1)
    ) |>
    summarise(mean_f1 = mean(f1), .by = c(dataset_name, strategy, input_type))

  # own_method first, then methods in method_order, then anything unlisted
  strategy_levels <- local({
    present <- unique(latency_df$strategy)
    preferred <- c("own_method", setdiff(normalize_strategy_name(method_order), c("own_method", "interhuman")))
    c(intersect(preferred, present), setdiff(present, preferred))
  })

  latency_f1_df <- latency_df |>
    left_join(f1_df, by = c("dataset_name", "strategy", "input_type")) |>
    filter(workflow_latency_s > 0, !is.na(mean_f1)) |>
    mutate(
      dataset_name = factor(dataset_name, levels = latency_dataset_order),
      strategy = factor(strategy, levels = strategy_levels),
      input_type = factor(input_type, levels = input_type_order)
    ) |>
    arrange(dataset_name, strategy, input_type)

  strategy_present <- levels(droplevels(latency_f1_df$strategy))

  method_colors <- method_color_map |>
    set_names(normalize_strategy_name(names(method_color_map)))

  stopifnot(
    "method_color_map is missing colors" = all(strategy_present %in% names(method_colors))
  )

  # plot --------------------------------------------------------------------

  inference_latency_f1_scatter_plot <- ggplot(
    latency_f1_df,
    aes(x = workflow_latency_s, y = mean_f1, fill = strategy, shape = input_type)
  ) +
    geom_point(color = "black", size = 2.8, stroke = 0.45, alpha = 0.8) +
    facet_grid(. ~ dataset_name, labeller = as_labeller(short_dataset_map)) +
    scale_x_log10(
      breaks = scales::breaks_log(n = 6),
      labels = scales::label_number(),
      expand = expansion(mult = c(0.08, 0.18))
    ) +
    scale_y_continuous(
      limits = c(0, 1),
      labels = scales::label_number(accuracy = 0.01),
      expand = expansion(mult = c(0.02, 0.06))
    ) +
    scale_fill_manual(
      values = method_colors[strategy_present],
      breaks = strategy_present,
      labels = coalesce(unname(latency_method_labels[strategy_present]), strategy_present),
      name = "Model",
      drop = FALSE
    ) +
    scale_shape_manual(
      values = c(full_img = 21, cht_crop = 24, patchwise = 22),
      breaks = input_type_order,
      labels = unname(input_type_label_map[input_type_order]),
      name = "Preproc",
      drop = FALSE
    ) +
    guides(
      fill = guide_legend(
        nrow = 1, byrow = TRUE,
        override.aes = list(shape = 21, color = "black", alpha = 1, size = 2.8)
      ),
      shape = guide_legend(
        nrow = 1, byrow = TRUE,
        override.aes = list(fill = "grey80", color = "black", alpha = 1, size = 2.8)
      )
    ) +
    labs(x = "Latency per full-image (s)", y = "F1@0.5 IoU") +
    theme(
      legend.position = "top",
      legend.direction = "horizontal",
      legend.title = element_text(size = 7.5, face = "bold"),
    ) +
    cowplot::panel_border()

  return(inference_latency_f1_scatter_plot)
}

inference_latency_f1_scatter_plot <- main()
inference_latency_f1_scatter_plot

rm(main)

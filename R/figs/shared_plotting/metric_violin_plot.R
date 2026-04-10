method_order <- c(
  "interhuman", "chem_screen", "keyence", "combined",
  "own_method", "cellpose_sam", "micro_sam", "stardist",
  "stardist_noscale",
  "stardist_50", "stardist_75", "stardist_100"
)
dataset_order = c("chem_screen", "keyence", "combined")


clean_df <- function(df, method, dataset, filter_FPS = FALSE, thresh_val = NULL) {
  df <- readr::read_csv(df, show_col_types = FALSE)

  if (method == "interhuman") {
    df <- df |> dplyr::mutate(file = paste0(root_name, ".png"))
    if (!is.null(thresh_val)) {
      df <- df |> dplyr::mutate(threshold = thresh_val)
    }
  }

  if (filter_FPS && "inst_seg_type" %in% names(df)) {
    df <- df[df$inst_seg_type == "fps", , drop = FALSE]
  }

  needed <- c("file", "threshold", "tp", "fp", "fn")
  df <- df |> dplyr::select(dplyr::all_of(needed))

  if (!is.null(thresh_val) && method != "interhuman") {
    df$threshold <- as.numeric(df$threshold)
    df <- df[abs(df$threshold - thresh_val) < 1e-4, , drop = FALSE]
  }

  df |>
    dplyr::mutate(
      method = method,
      dataset = dataset
    )
}

### 4a ap, f1, recall over validation images
plot_from_spec <- function(
    specs,
    threshold,
    metrics = c("f1", "recall", "ap"),
    interhuman_agreement_df = NULL,
    color_map = method_color_map,
    label_map = method_label_map,
    metric_map = metric_hash,
    return_table = FALSE
) {
  specs <- as_tibble(specs)

  if (!"filter_fps" %in% names(specs)) specs$filter_fps <- TRUE

  dfs <- lapply(seq_len(nrow(specs)), function(i) {
    clean_df(
      df = specs$df[i],
      method = specs$method[i],
      dataset = specs$dataset[i],
      filter_FPS = specs$filter_fps[i],
      thresh_val = threshold
    )
  })

  dat <- bind_rows(dfs)

  dataset_order <- intersect(dataset_order, unique(dat$dataset))
  present_order <- intersect(method_order, unique(dat$method))

  metric_levels <- c("ap", "recall", "f1")
  metrics <- intersect(metrics, metric_levels)

  plot_df <- dat |>
    mutate(
      ap = ifelse(tp + fp > 0, tp / (tp + fp), 0),
      recall = ifelse(tp + fn > 0, tp / (tp + fn), 0),
      f1 = ifelse(
        !is.na(ap) & !is.na(recall) & (ap + recall) > 0,
        2 * ap * recall / (ap + recall),
        0
      ),
      method = factor(method, levels = present_order),
      dataset = factor(dataset, levels = dataset_order)
    ) |>
    pivot_longer(
      cols = c(ap, recall, f1),
      names_to = "metric",
      values_to = "value"
    ) |>
    filter(metric %in% metrics) |>
    mutate(metric = factor(metric, levels = metrics))

    if (return_table == TRUE) {
      return(plot_df)
    }

  p <- ggplot(plot_df, aes(x = method, y = value, fill = method, colour = method)) +
    geom_violin(
      trim = TRUE,
      alpha = 0.2,
      linewidth = 0.3
    ) +
    geom_boxplot(
      width = 0.18,
      outlier.shape = NA,
      alpha = 0.35,
      linewidth = 0.3,
      fill = NA,
      color = "black"
    ) +
    geom_point(
      aes(fill = method),
      shape = 21,
      colour = "black",
      stroke = 0.35,
      alpha = 0.35,
      size = 1.8,
      position = position_jitter(width = 0.2, height = 0)
    ) +
    scale_x_discrete(labels = label_map, drop = TRUE) +
    scale_y_continuous(
      limits = c(0, 1),
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_fill_manual(values = color_map, labels = label_map) +
    scale_colour_manual(values = color_map, labels = label_map) +
    labs(
      x = "Method",
      y = NULL,
      fill = "Method",
      colour = "Method"
    ) +
    theme(
      axis.text.x = element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = element_blank(),
      strip.text = element_text(face = "plain"),
      axis.title.y.left = element_text(),
      axis.title.y.right = element_blank(),
      plot.margin = margin(r = 2*margin_spacer_right(plot_df$dataset))
    )
  n_datasets <- dplyr::n_distinct(plot_df$dataset)

  if (n_datasets > 1) {
    p <- p + facet_grid(
      metric ~ dataset,
      scales = "free_x",
      space = "free_x",
      labeller = labeller(
        metric = as_labeller(metric_map),
        dataset = as_labeller(short_dataset_map)
      )
    )
  } else {
    p <- p + facet_wrap(~ metric, labeller = as_labeller(metric_map))
  }

  p
}


## function for different between cht predictions, adding patches, and OG full-img approch
plot_delta_from_spec <- function(
    specs,
    threshold,
    delta_variants = c("cht", "patchwise"),
    delta_label_map = c(
      cht = "CHT - original",
      patchwise = "Patchwise - original"
    ),
    color_map = c(
      cht = "darkred",
      patchwise = "darkblue"
    ),
    label_map = method_label_map
) {
  specs <- as_tibble(specs)

  if (!"filter_fps" %in% names(specs)) {
    specs$filter_fps <- TRUE
  }

  if (!"variant" %in% names(specs)) {
    stop("specs must contain a 'variant' column with values such as 'original', 'cht', and 'patchwise'.")
  }

  dfs <- lapply(seq_len(nrow(specs)), function(i) {
    clean_df(
      df = specs$df[i],
      method = specs$method[i],
      dataset = specs$dataset[i],
      filter_FPS = specs$filter_fps[i],
      thresh_val = threshold
    ) |>
      dplyr::mutate(variant = specs$variant[i])
  })

  dat <- bind_rows(dfs)

  present_method_order <- intersect(method_order, unique(dat$method))
  present_dataset_order <- intersect(dataset_order, unique(dat$dataset))
  present_delta_order <- intersect(delta_variants, unique(dat$variant))

  metric_df <- dat |>
    dplyr::mutate(
      ap = ifelse(tp + fp > 0, tp / (tp + fp), NA_real_),
      recall = ifelse(tp + fn > 0, tp / (tp + fn), NA_real_),
      f1 = ifelse(
        !is.na(ap) & !is.na(recall) & (ap + recall) > 0,
        2 * ap * recall / (ap + recall),
        NA_real_
      )
    ) |>
    dplyr::select(file, method, dataset, variant, f1)

  dupes <- metric_df |>
    dplyr::count(file, method, dataset, variant) |>
    dplyr::filter(n > 1)

  if (nrow(dupes) > 0) {
    stop("Non-unique file/method/dataset/variant combinations found after filtering. Check thresholding or duplicate rows.")
  }

  wide_df <- metric_df |>
    tidyr::pivot_wider(
      names_from = variant,
      values_from = f1
    )

  if (!"original" %in% names(wide_df)) {
    stop("No 'original' variant found after pivoting; cannot compute deltas.")
  }

  missing_delta_vars <- setdiff(delta_variants, names(wide_df))
  if (length(missing_delta_vars) > 0) {
    stop(
      paste0(
        "These delta variants were not found after pivoting: ",
        paste(missing_delta_vars, collapse = ", ")
      )
    )
  }

  delta_df <- wide_df |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(delta_variants),
        ~ .x - original
      )
    ) |>
    dplyr::select(file, method, dataset, dplyr::all_of(delta_variants)) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(delta_variants),
      names_to = "variant",
      values_to = "delta_f1"
    ) |>
    dplyr::mutate(
      method = factor(method, levels = present_method_order),
      dataset = factor(dataset, levels = present_dataset_order),
      variant = factor(variant, levels = present_delta_order)
    )

  p <- ggplot(
    delta_df,
    aes(x = method, y = delta_f1, fill = variant, colour = variant)
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.35,
      colour = "black"
    ) +
    geom_boxplot(
      position = position_dodge(width = 0.75),
      width = 0.55,
      outlier.shape = NA,
      alpha = 0.35,
      linewidth = 0.3
    ) +
    geom_point(
      position = position_jitterdodge(
        jitter.width = 0.12,
        dodge.width = 0.75
      ),
      alpha = 0.65,
      size = 1.2
    ) +
    scale_x_discrete(labels = label_map, drop = TRUE) +
    scale_fill_manual(values = color_map, labels = delta_label_map, drop = TRUE) +
    scale_colour_manual(values = color_map, labels = delta_label_map, drop = TRUE) +
    labs(
      x = "Method",
      y = expression(Delta * " Per-Image F1 vs. full-img"),
      fill = NULL,
      colour = NULL
    ) +
    theme(
      axis.text.x = element_text(angle = -30, hjust = 0, vjust = 1),
      strip.background = element_blank(),
      strip.text = element_text(face = "plain"),
      axis.title.y.left = element_text(),
      axis.title.y.right = element_blank(),
      plot.margin = margin(r = 2 * margin_spacer_right(delta_df$dataset))
    )

  n_datasets <- dplyr::n_distinct(delta_df$dataset)

  if (n_datasets > 1) {
    p <- p + facet_grid(
      . ~ dataset,
      scales = "free_x",
      space = "free_x",
      labeller = labeller(
        dataset = as_labeller(short_dataset_map)
      )
    )
  }

  p
}

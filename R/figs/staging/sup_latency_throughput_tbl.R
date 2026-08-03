normalize_latency_strategy <- function(x) {
  x_chr <- as.character(x)
  x_norm <- tolower(trimws(x_chr))
  x_norm <- gsub("[^a-z0-9]+", "_", x_norm)
  x_norm <- gsub("(^_+|_+$)", "", x_norm)

  dplyr::case_when(
    x_norm %in% c("u_net", "unet", "u_net_pipeline", "own_method") ~ "own_method",
    x_norm %in% c("cellpose_sam", "cellposesam", "cp_sam") ~ "cellpose_sam",
    x_norm %in% c("microsam", "micro_sam") ~ "micro_sam",
    x_norm %in% c("stardist", "star_dist") ~ "stardist",
    TRUE ~ x_norm
  )
}

normalize_latency_scope <- function(x) {
  x_chr <- as.character(x)
  x_norm <- tolower(trimws(x_chr))
  x_norm <- gsub("[^a-z0-9]+", "_", x_norm)
  x_norm <- gsub("(^_+|_+$)", "", x_norm)

  dplyr::case_when(
    x_norm %in% c("full_img", "full_image") ~ "full_img",
    x_norm %in% c("cht", "cht_crop", "crop_by_cht") ~ "cht",
    x_norm %in% c("patches", "patchwise", "cht_patch", "cht_patches") ~ "patches",
    x_norm %in% c("hspc", "hspc_segmentation") ~ "hspc",
    x_norm %in% c("prep", "preprocessing", "cht_crop_rotate_patch") ~ "prep",
    TRUE ~ x_norm
  )
}

build_single_image_component_latency_summary <- function(
    latency_tbl,
    method_order,
    dataset_order = c("keyence", "combined", "chem_screen"),
    method_label_map,
    short_dataset_map,
    latency_col = "ms_per_full_img_equiv",
    summary_fun = median
) {

  latency_tbl <- tibble::as_tibble(latency_tbl)

  num_col <- function(df, col) {
    if (col %in% names(df)) {
      suppressWarnings(as.numeric(df[[col]]))
    } else {
      rep(NA_real_, nrow(df))
    }
  }

  chr_col <- function(df, col) {
    if (col %in% names(df)) {
      as.character(df[[col]])
    } else {
      rep(NA_character_, nrow(df))
    }
  }

  first_nonmissing <- function(x) {
    x <- x[!is.na(x) & x != ""]
    if (length(x) == 0) {
      return(NA)
    }
    x[[1]]
  }

  max_or_na <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[is.finite(x)]

    if (length(x) == 0) {
      return(NA_real_)
    }

    max(x, na.rm = TRUE)
  }

  summary_or_na <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[is.finite(x)]

    if (length(x) == 0) {
      return(NA_real_)
    }

    summary_fun(x, na.rm = TRUE)
  }

  method_label_map_local <- c(
    method_label_map,
    own_method = "U-Net\nPipeline",
    stardist = "StarDist",
    cellpose_sam = "Cellpose-\nSAM",
    micro_sam = "microSAM"
  )

  method_label_map_local <- method_label_map_local[
    !duplicated(names(method_label_map_local), fromLast = TRUE)
  ]

  clean_tbl <- latency_tbl |>
    dplyr::mutate(
      strategy = normalize_latency_strategy(.data$strategy),
      dataset_name = as.character(.data$dataset_name),
      input_scope_norm = normalize_latency_scope(.data$input_scope),

      component_latency_ms = num_col(latency_tbl, latency_col),
      latency_per_input_ms = num_col(latency_tbl, "ms_per_input"),

      wall_time_mean_s = num_col(latency_tbl, "wall_time_mean_s"),
      wall_time_median_s = num_col(latency_tbl, "wall_time_median_s"),
      wall_time_std_s = num_col(latency_tbl, "wall_time_std_s"),
      wall_time_min_s = num_col(latency_tbl, "wall_time_min_s"),
      wall_time_max_s = num_col(latency_tbl, "wall_time_max_s"),

      throughput_full_img_equiv_per_s =
        num_col(latency_tbl, "throughput_full_img_equiv_per_s"),
      throughput_inputs_per_s =
        num_col(latency_tbl, "throughput_inputs_per_s"),

      batch_size = num_col(latency_tbl, "batch_size"),
      n_inputs = num_col(latency_tbl, "n_inputs"),
      n_full_img_equiv = num_col(latency_tbl, "n_full_img_equiv"),
      n_patches_equiv = num_col(latency_tbl, "n_patches_equiv"),
      patches_per_full_img = num_col(latency_tbl, "patches_per_full_img"),

      warmup_runs = num_col(latency_tbl, "warmup_runs"),
      repeat_runs = num_col(latency_tbl, "repeat_runs"),

      peak_cpu_ram_gb = num_col(latency_tbl, "peak_cpu_ram_gb"),

      peak_gpu_vram_gb = dplyr::coalesce(
        num_col(latency_tbl, "nvidia_smi_gpu_vram_peak_gb"),
        num_col(latency_tbl, "peak_gpu_reserved_gb"),
        num_col(latency_tbl, "peak_gpu_allocated_gb")
      ),

      gpu_class = chr_col(latency_tbl, "gpu_name"),
      device = chr_col(latency_tbl, "device"),
      benchmark_stage = chr_col(latency_tbl, "stage"),
      gpu_query_note = chr_col(latency_tbl, "gpu_query_note")
    ) |>
    dplyr::filter(
      dataset_name %in% dataset_order,
      input_scope_norm %in% c(
        "cht",
        "prep",
        "hspc",
        "full_img",
        "patches"
      ),
      !is.na(component_latency_ms),
      component_latency_ms > 0
    )

  component_summary <- clean_tbl |>
    dplyr::group_by(
      dataset_name,
      strategy,
      input_scope_norm
    ) |>
    dplyr::summarise(
      component_latency_ms = summary_or_na(component_latency_ms),
      component_latency_s = component_latency_ms / 1000,

      latency_per_input_ms = summary_or_na(latency_per_input_ms),

      wall_time_mean_s = summary_or_na(wall_time_mean_s),
      wall_time_median_s = summary_or_na(wall_time_median_s),
      wall_time_std_s = summary_or_na(wall_time_std_s),
      wall_time_min_s = summary_or_na(wall_time_min_s),
      wall_time_max_s = summary_or_na(wall_time_max_s),

      throughput_full_img_equiv_per_s =
        summary_or_na(throughput_full_img_equiv_per_s),
      throughput_inputs_per_s =
        summary_or_na(throughput_inputs_per_s),

      batch_size = first_nonmissing(batch_size),
      effective_image_batch = 1,

      n_inputs = max_or_na(n_inputs),
      n_full_img_equiv = max_or_na(n_full_img_equiv),
      n_patches_equiv = max_or_na(n_patches_equiv),
      patches_per_full_img = max_or_na(patches_per_full_img),

      warmup_runs = max_or_na(warmup_runs),
      repeat_runs = max_or_na(repeat_runs),

      peak_cpu_ram_gb = max_or_na(peak_cpu_ram_gb),
      peak_gpu_vram_gb = max_or_na(peak_gpu_vram_gb),

      gpu_class = first_nonmissing(gpu_class),
      device = first_nonmissing(device),
      benchmark_stage = first_nonmissing(benchmark_stage),
      gpu_query_note = first_nonmissing(gpu_query_note),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      input_scope_chr = dplyr::case_when(
        strategy == "own_method" & input_scope_norm == "cht" ~
          "CHT segmentation",
        input_scope_norm == "prep" ~
          "Patch preparation",
        strategy == "own_method" & input_scope_norm == "hspc" ~
          "HSPC segmentation",
        input_scope_norm == "full_img" ~
          "Full image",
        input_scope_norm == "cht" ~
          "Cht",
        input_scope_norm == "patches" ~
          "CHT + patch",
        TRUE ~ as.character(input_scope_norm)
      ),

      input_representation = dplyr::case_when(
        input_scope_norm == "full_img" ~ "Full-img",
        input_scope_norm == "cht" ~ "CHT crop",
        input_scope_norm %in% c("patches", "hspc") ~ "CHT+Patch",
        input_scope_norm == "prep" ~ "Patch prep",
        TRUE ~ as.character(input_scope_norm)
      ),

      method_lab = dplyr::case_when(
        input_scope_norm == "prep" ~ "Patch Prep",
        TRUE ~ dplyr::recode(
          strategy,
          !!!method_label_map_local,
          .default = strategy
        )
      ),

      method_lab_one_line = gsub("\n", " ", method_lab),

      dataset_lab = dplyr::recode(
        dataset_name,
        !!!short_dataset_map,
        .default = dataset_name
      ),

      group_header = paste0(
        dataset_lab,
        " — ",
        method_lab_one_line
      ),

      row_stub = input_scope_chr
    )

  method_order_clean <- normalize_latency_strategy(method_order)

  methods_present <- unique(component_summary$strategy)

  method_order_plot <- c(
    "own_method",
    setdiff(method_order_clean, c("own_method", "interhuman"))
  )

  method_order_plot <- c(
    intersect(method_order_plot, methods_present),
    setdiff(methods_present, method_order_plot)
  )

  component_summary |>
    dplyr::mutate(
      dataset_name = factor(dataset_name, levels = dataset_order),

      strategy_group = dplyr::case_when(
        input_scope_norm == "prep" ~ "n_a",
        TRUE ~ as.character(strategy)
      ),

      strategy_group_order = dplyr::case_when(
        strategy_group == "own_method" ~ 1,
        strategy_group == "n_a" ~ 2,
        strategy_group == "stardist" ~ 3,
        strategy_group == "cellpose_sam" ~ 4,
        strategy_group == "micro_sam" ~ 5,
        TRUE ~ 99
      ),

      input_scope_order = dplyr::case_when(
        input_scope_norm == "cht" & strategy == "own_method" ~ 1,
        input_scope_norm == "hspc" & strategy == "own_method" ~ 2,
        input_scope_norm == "prep" ~ 1,
        input_scope_norm == "full_img" ~ 1,
        input_scope_norm == "patches" ~ 2,
        input_scope_norm == "cht" ~ 3,
        TRUE ~ 99
      ),

      input_representation = factor(
        input_representation,
        levels = c("Full-img", "CHT crop", "CHT+Patch", "Patch prep")
      )
    ) |>
    dplyr::arrange(
      dataset_name,
      strategy_group_order,
      input_scope_order
    )

}

build_single_image_component_latency_gt <- function(summary_tbl) {

  display_tbl <- summary_tbl |>
    dplyr::select(
      group_header,
      row_stub,

      input_representation,
      batch_size,
      effective_image_batch,
      n_full_img_equiv,
      n_inputs,
      patches_per_full_img,

      component_latency_s,
      latency_per_input_ms,
      throughput_full_img_equiv_per_s,
      throughput_inputs_per_s,
      wall_time_std_s,

      peak_gpu_vram_gb,
      peak_cpu_ram_gb,
      warmup_runs,
      repeat_runs,
      gpu_class
    )

  display_tbl |>
    gt::gt(
      groupname_col = "group_header",
      rowname_col = "row_stub"
    ) |>
    gt::tab_stubhead(label = "Component/input") |>
    gt::cols_label(
      input_representation = "Input",
      batch_size = "Batch",
      effective_image_batch = "Image batch",
      n_full_img_equiv = "Images",
      n_inputs = "Inputs",
      patches_per_full_img = "Patches/image",

      component_latency_s = "Latency / image equiv. (s)",
      latency_per_input_ms = "Latency / input (ms)",
      throughput_full_img_equiv_per_s = "Image equiv./s",
      throughput_inputs_per_s = "Inputs/s",
      wall_time_std_s = "Run SD (s)",

      peak_gpu_vram_gb = "Peak GPU VRAM (GB)",
      peak_cpu_ram_gb = "Peak CPU RAM (GB)",
      warmup_runs = "Warmups",
      repeat_runs = "Repeats",
      gpu_class = "GPU class"
    ) |>
    gt::tab_spanner(
      label = "Benchmark input",
      columns = c(
        input_representation,
        batch_size,
        effective_image_batch,
        n_full_img_equiv,
        n_inputs,
        patches_per_full_img
      )
    ) |>
    gt::tab_spanner(
      label = "Single-component latency",
      columns = c(
        component_latency_s,
        latency_per_input_ms,
        throughput_full_img_equiv_per_s,
        throughput_inputs_per_s,
        wall_time_std_s
      )
    ) |>
    gt::tab_spanner(
      label = "Resource use / benchmark context",
      columns = c(
        peak_gpu_vram_gb,
        peak_cpu_ram_gb,
        warmup_runs,
        repeat_runs,
        gpu_class
      )
    ) |>
    gt::fmt_number(
      columns = c(
        batch_size,
        effective_image_batch,
        n_full_img_equiv,
        n_inputs,
        warmup_runs,
        repeat_runs
      ),
      decimals = 0
    ) |>
    gt::fmt_number(
      columns = patches_per_full_img,
      decimals = 1
    ) |>
    gt::fmt_number(
      columns = c(
        component_latency_s,
        wall_time_std_s
      ),
      decimals = 2
    ) |>
    gt::fmt_number(
      columns = latency_per_input_ms,
      decimals = 1
    ) |>
    gt::fmt_number(
      columns = c(
        throughput_full_img_equiv_per_s,
        throughput_inputs_per_s
      ),
      decimals = 3
    ) |>
    gt::fmt_number(
      columns = c(
        peak_gpu_vram_gb,
        peak_cpu_ram_gb
      ),
      decimals = 2
    ) |>
    gt::fmt_missing(
      columns = gt::everything(),
      missing_text = "—"
    ) |>
    gt::tab_options(
      table.font.size = gt::px(10),
      data_row.padding = gt::px(2),
      row_group.font.weight = "bold",
      row_group.background.color = "#F3F3F3",
      stub.font.weight = "bold",
      column_labels.font.weight = "bold",
      table.width = gt::pct(100),
      table.layout = "fixed"
    ) |>
    gt::cols_width(
      row_stub ~ gt::px(165),
      input_representation ~ gt::px(75),
      batch_size ~ gt::px(55),
      effective_image_batch ~ gt::px(65),
      n_full_img_equiv ~ gt::px(60),
      n_inputs ~ gt::px(60),
      patches_per_full_img ~ gt::px(75),
      gpu_class ~ gt::px(95),
      gt::everything() ~ gt::px(75)
    )
}

## batch_size - 16 were ran with only allowing for one root at time
own_method_latency_sgl_img <- own_method_latency_df |>
  dplyr::mutate(
    input_scope = tolower(trimws(as.character(input_scope))),
    batch_size = suppressWarnings(as.numeric(batch_size))
  ) |>
  dplyr::filter(
    (input_scope == "cht"  & batch_size == 1) |
      (input_scope == "hspc" & batch_size == 16) |
      input_scope == "prep"
  )

best_gen_sgl_img_latency_df <- gen_latency_throughput_dervied_obj |>
  filter(comparison_dir == "main") |>
  group_by(strategy, dataset_name, input_scope) |>
  slice_min(ms_per_full_img_equiv, n=1)

lat_shared_cols <- intersect(names(own_method_latency_sgl_img), names(best_gen_sgl_img_latency_df))

latency_sgl_img_comb <- dplyr::bind_rows(
  own_method_latency_sgl_img |> dplyr::select(dplyr::all_of(lat_shared_cols)),
  best_gen_sgl_img_latency_df |> dplyr::select(dplyr::all_of(lat_shared_cols))
)

## batch_size - 16 were ran with only allowing for one root at time
best_own_method_throughput <- own_method_latency_df |>
  dplyr::mutate(
    input_scope = tolower(trimws(as.character(input_scope))),
    batch_size = suppressWarnings(as.numeric(batch_size))
  ) |>
  group_by(strategy, dataset_name, input_scope) |>
  slice_min(ms_per_full_img_equiv, n=1) |>
  ungroup()

best_gen_throughput_df <- gen_latency_throughput_dervied_obj |>
  filter(comparison_dir == "throughput") |>
  group_by(strategy, dataset_name, input_scope) |>
  slice_min(ms_per_full_img_equiv, n=1) |>
  ungroup()

tp_shared_cols <- intersect(names(best_own_method_throughput), names(best_gen_throughput_df))

throughput_comb <- dplyr::bind_rows(
  best_own_method_throughput |> dplyr::select(dplyr::all_of(tp_shared_cols)),
  best_gen_throughput_df |> dplyr::select(dplyr::all_of(tp_shared_cols))
)

single_image_component_latency_summary_numeric <-
  build_single_image_component_latency_summary(
    latency_tbl = latency_sgl_img_comb,
    method_order = method_order,
    dataset_order = c("keyence", "combined", "chem_screen"),
    method_label_map = method_label_map,
    short_dataset_map = short_dataset_map,
    latency_col = "ms_per_full_img_equiv",
    summary_fun = median
  )

single_image_component_latency_summary_numeric |>
  dplyr::count(group_header, row_stub) |>
  print(n = Inf)

single_image_component_latency_gt <-
  build_single_image_component_latency_gt(
    single_image_component_latency_summary_numeric
  )

single_image_component_latency_gt

throughput_latency_summary_numeric <-
  build_single_image_component_latency_summary(
    latency_tbl = throughput_comb,
    method_order = method_order,
    dataset_order = c("keyence", "combined", "chem_screen"),
    method_label_map = method_label_map,
    short_dataset_map = short_dataset_map,
    latency_col = "ms_per_full_img_equiv",
    summary_fun = median
  )

throughput_latency_summary_numeric |>
  dplyr::count(group_header, row_stub) |>
  print(n = Inf)

throughput_component_gt <-
  build_single_image_component_latency_gt(
    throughput_latency_summary_numeric
  )

throughput_component_gt


make_log_tile_width <- function(x_log, width_fraction = 0.85) {
  x_log <- sort(unique(x_log[is.finite(x_log)]))

  if (length(x_log) <= 1) {
    return(0.3)
  }

  min(diff(x_log)) * width_fraction
}

make_drug_plot_df <- function(
    treatment_counts_df,
    untreated_x = 0.0015
) {
  treatment_counts_df |>
    mutate(
      concentration = as.numeric(concentration),
      treatment_clean = str_to_lower(treatment),
      concentration_plot = if_else(
        treatment_clean == "untreated" | concentration == 0,
        untreated_x,
        concentration
      ),
      tp = as.numeric(tp),
      fp = as.numeric(fp),
      model_count = tp + fp
    ) |>
    select(
      root_name,
      model_treatment,
      treatment,
      concentration,
      concentration_plot,
      mcherry_score,
      model_count
    ) |>
    pivot_longer(
      cols = c(mcherry_score, model_count),
      names_to = "score_type",
      values_to = "score"
    ) |>
    mutate(
      score = as.numeric(score),
      score_type = recode(
        score_type,
        mcherry_score = "Human Count",
        model_count = "Model Count"
      )
    )
}

compute_drug_signal_metrics <- function(
    plot_df,
    signal_metric = c("signal_over_se", "snr")
) {
  signal_metric <- match.arg(signal_metric)

  plot_df |>
    mutate(
      treatment_clean = str_to_lower(treatment),
      is_untreated = treatment_clean == "untreated"
    ) |>
    group_by(model_treatment, score_type) |>
    mutate(
      untreated_mean = mean(score[is_untreated], na.rm = TRUE),
      untreated_sd   = sd(score[is_untreated], na.rm = TRUE),
      untreated_n    = sum(is_untreated & !is.na(score))
    ) |>
    ungroup() |>
    filter(!is_untreated) |>
    group_by(
      model_treatment,
      treatment,
      concentration_plot,
      score_type
    ) |>
    summarise(
      treated_mean = mean(score, na.rm = TRUE),
      treated_sd   = sd(score, na.rm = TRUE),
      treated_n    = sum(!is.na(score)),

      untreated_mean = first(untreated_mean),
      untreated_sd   = first(untreated_sd),
      untreated_n    = first(untreated_n),

      signal = treated_mean - untreated_mean,
      abs_signal = abs(signal),

      pooled_sd = sqrt(
        ((treated_n - 1) * treated_sd^2 +
           (untreated_n - 1) * untreated_sd^2) /
          (treated_n + untreated_n - 2)
      ),

      snr = abs_signal / pooled_sd,

      signal_over_se = abs_signal / sqrt(
        treated_sd^2 / treated_n +
          untreated_sd^2 / untreated_n
      ),

      .groups = "drop"
    ) |>
    mutate(
      signal_value = if (signal_metric == "signal_over_se") {
        signal_over_se
      } else {
        snr
      },
      signal_label = if_else(
        is.finite(signal_value),
        sprintf("%.1f", signal_value),
        "NA"
      )
    )
}

make_drug_x_scale <- function(
    drug_df,
    untreated_x,
    include_untreated = TRUE,
    digits = 3
) {
  treated_concs <- drug_df |>
    mutate(
      concentration_plot = as.numeric(concentration_plot),
      treatment_clean = str_to_lower(treatment)
    ) |>
    filter(
      treatment_clean != "untreated",
      is.finite(concentration_plot),
      concentration_plot > 0
    ) |>
    pull(concentration_plot) |>
    unique() |>
    sort()

  if (length(treated_concs) == 0) {
    stop("No positive treated concentrations found.")
  }

  if (include_untreated) {
    breaks <- c(untreated_x, treated_concs) |>
      unique() |>
      sort()
  } else {
    breaks <- treated_concs |>
      unique() |>
      sort()
  }

  labels <- ifelse(
    abs(breaks - untreated_x) < .Machine$double.eps^0.5,
    "Untreated",
    formatC(breaks, format = "f", digits = digits)
  )

  labels <- ifelse(
    labels == "Untreated",
    labels,
    sub("\\.?0+$", "", labels)
  )

  list(
    breaks = breaks,
    breaks_log = log10(breaks),
    labels = labels,
    limits = range(log10(c(untreated_x, treated_concs)), na.rm = TRUE)
  )
}

plot_single_drug_response_with_signal <- function(
    plot_df,
    drug,
    untreated_x = NULL,
    untreated_dilution_factor = 3,
    signal_metric = c("signal_over_se", "snr"),
    point_jitter_width_log = 0.025,
    x_label_digits = 3
) {
  signal_metric <- match.arg(signal_metric)

  plot_df_use <- plot_df |>
    mutate(
      concentration_plot = as.numeric(concentration_plot),
      concentration = as.numeric(concentration),
      treatment_clean = str_to_lower(treatment),
      score = as.numeric(score)
    ) |>
    filter(model_treatment == drug)

  if (nrow(plot_df_use) == 0) {
    stop("No rows found for drug: ", drug)
  }

  if (is.null(untreated_x)) {
    min_positive <- plot_df_use |>
      filter(
        treatment_clean != "untreated",
        is.finite(concentration_plot),
        concentration_plot > 0
      ) |>
      summarise(min_positive = min(concentration_plot, na.rm = TRUE)) |>
      pull(min_positive)

    if (!is.finite(min_positive)) {
      min_positive <- plot_df_use |>
        filter(
          is.finite(concentration),
          concentration > 0
        ) |>
        summarise(min_positive = min(concentration, na.rm = TRUE)) |>
        pull(min_positive)
    }

    if (!is.finite(min_positive)) {
      stop("Could not determine a positive concentration for drug: ", drug)
    }

    untreated_x_use <- min_positive / untreated_dilution_factor
  } else {
    untreated_x_use <- untreated_x
  }

  plot_df_use <- plot_df_use |>
    mutate(
      concentration_plot = if_else(
        treatment_clean == "untreated" | concentration_plot == 0,
        untreated_x_use,
        concentration_plot
      ),
      x_log = log10(concentration_plot)
    )

  drug_response_metrics <- compute_drug_signal_metrics(
    plot_df = plot_df_use,
    signal_metric = signal_metric
  ) |>
    mutate(
      x_log = log10(concentration_plot)
    )


  x_scale <- make_drug_x_scale(
    drug_df = plot_df_use,
    untreated_x = untreated_x_use,
    include_untreated = TRUE,
    digits = x_label_digits
  )

  heatmap_x_scale <- make_drug_x_scale(
    drug_df = plot_df_use,
    untreated_x = untreated_x_use,
    include_untreated = FALSE,
    digits = x_label_digits
  )

  tile_width_log <- make_log_tile_width(
    x_log = heatmap_x_scale$breaks_log,
    width_fraction = 0.85
  )

  shared_x_limits <- c(
    x_scale$limits[1] - tile_width_log / 2,
    x_scale$limits[2] + tile_width_log / 2
  )

  p_counts <- ggplot(
    plot_df_use,
    aes(
      x = x_log,
      y = score,
      color = score_type,
      group = score_type
    )
  ) +
    geom_point(
      position = position_jitter(width = point_jitter_width_log, height = 0),
      alpha = 0.55,
      size = 1.6
    ) +
    stat_summary(
      fun = mean,
      geom = "line",
      linewidth = 1
    ) +
    stat_summary(
      fun.data = mean_se,
      geom = "errorbar",
      width = 0.025,
      linewidth = 0.5
    ) +
    scale_x_continuous(
      breaks = x_scale$breaks_log,
      labels = x_scale$labels,
      limits = shared_x_limits,
      expand = expansion(mult = c(0.03, 0.03))
    ) +
    labs(
      title = drug,
      x = NULL,
      y = "HSPC Count",
      color = NULL
    ) +
    theme_cowplot() +
    theme(
      legend.position = "bottom",
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      plot.margin = margin(t = 5, r = 5, b = 0, l = 5)
    )

  p_signal_heatmap <- ggplot(
    drug_response_metrics,
    aes(
      x = x_log,
      y = score_type,
      fill = signal_value
    )
  ) +
    geom_tile(
      color = "white",
      linewidth = 0.4,
      width = tile_width_log,
      height = 0.9
    ) +
    geom_text(
      aes(label = signal_label),
      size = 3
    ) +
    scale_x_continuous(
      breaks = heatmap_x_scale$breaks_log,
      labels = heatmap_x_scale$labels,
      limits = shared_x_limits,
      expand = expansion(mult = c(0.03, 0.03))
    ) +
    labs(
      x = "Concentration (uM)",
      y = NULL,
      fill = if (signal_metric == "signal_over_se") "|Signal| / SE" else "SNR"
    ) +
    theme_cowplot() +
    theme(
      legend.position = "bottom",
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.text.y = element_text(size = 9),
      strip.text = element_blank(),
      strip.background = element_blank(),
      plot.margin = margin(t = -8, r = 5, b = 5, l = 5)
    )

  combined_plot <- p_counts / p_signal_heatmap +
    plot_layout(
      heights = c(2.5, 0.75),
      guides = "collect"
    ) &
    theme(
      legend.position = "bottom"
    )

  list(
    drug = drug,
    untreated_x = untreated_x_use,
    plot = combined_plot,
    metrics = drug_response_metrics,
    raw_plot = p_counts,
    signal_heatmap = p_signal_heatmap,
    x_breaks = x_scale$breaks,
    x_breaks_log = x_scale$breaks_log,
    x_labels = x_scale$labels
  )
}

plot_each_drug_response_with_signal <- function(
    plot_df,
    treatment_list = NULL,
    untreated_x = NULL,
    untreated_dilution_factor = 3,
    signal_metric = c("signal_over_se", "snr"),
    point_jitter_width = 0.03,
    x_label_digits = 3
) {
  signal_metric <- match.arg(signal_metric)

  if (is.null(treatment_list)) {
    treatment_list <- plot_df |>
      distinct(model_treatment) |>
      pull(model_treatment) |>
      sort()
  }

  out <- map(
    treatment_list,
    function(drug) {
      plot_single_drug_response_with_signal(
        plot_df = plot_df,
        drug = drug,
        untreated_x = untreated_x,
        untreated_dilution_factor = untreated_dilution_factor,
        signal_metric = signal_metric,
        point_jitter_width = point_jitter_width,
        x_label_digits = x_label_digits
      )
    }
  )

  names(out) <- treatment_list
  out
}

save_each_drug_plot <- function(
    drug_plot_list,
    output_dir,
    width = 7,
    height = 6,
    dpi = 300,
    device = "png"
) {
  output_dir <- path_expand(output_dir)
  dir_create(output_dir)

  iwalk(
    drug_plot_list,
    function(x, drug) {
      out_path <- path(
        output_dir,
        paste0(drug, "_drug_response_signal.", device)
      )

      ggsave(
        filename = out_path,
        plot = x$plot,
        width = width,
        height = height,
        dpi = dpi
      )
    }
  )

  invisible(output_dir)
}


plot_df <- make_drug_plot_df(
  treatment_counts_df = chem_screen_treatment_counts_df,
  untreated_x = 0.0015
)

drug_plot_list <- plot_each_drug_response_with_signal(
  plot_df = plot_df,
  treatment_list = c(
    "ibrutinib",
    "gilteritinib",
    "quizartinib",
    "crenolanib",
    "dactinomycin"
  ),
  signal_metric = "signal_over_se",
  untreated_x = NULL,
  untreated_dilution_factor = 3
)

all_drug_metrics <- imap_dfr(
  drug_plot_list,
  ~ .x$metrics |> mutate(plot_drug = .y)
)

all_drug_metrics

drug_plot_list$ibrutinib$plot
drug_plot_list$gilteritinib$plot

output_pdf <- path_expand(
  "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/inference/own_methods/full_pipeline/treat_untreat_inf_alt_rot/drug_response_plots/all_drug_response_plots.pdf"
)

dir_create(path_dir(output_pdf))

pdf(
  file = output_pdf,
  width = 7,
  height = 6,
  onefile = TRUE
)

for (drug in names(drug_plot_list)) {
  print(drug_plot_list[[drug]]$plot)
}

dev.off()

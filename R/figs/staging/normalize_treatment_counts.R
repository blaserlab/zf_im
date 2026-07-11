library(dr4pl)
# Drug-response plots normalized to each drug's untreated HSPC abundance.
#
# Normalization: each score is expressed as % of the per-drug, per-score-type
# mean untreated value. Dose-response curves are fit only to positive treated
# concentrations using raw replicate values.

make_log_tile_width <- function(x_log, width_fraction = 0.85) {
  x_log <- sort(unique(x_log[is.finite(x_log)]))
  if (length(x_log) <= 1) return(0.3)
  min(diff(x_log)) * width_fraction
}


make_percent_hspc_plot_df <- function(treatment_counts_df) {
  treatment_counts_df |>
    mutate(
      concentration   = as.numeric(concentration),
      treatment_clean = str_to_lower(treatment),
      tp              = as.numeric(tp),
      fp              = as.numeric(fp),
      model_count     = tp + fp
    ) |>
    select(
      root_name, model_treatment, treatment, treatment_clean,
      concentration, mcherry_score, model_count
    ) |>
    pivot_longer(
      cols      = c(mcherry_score, model_count),
      names_to  = "score_type",
      values_to = "score"
    ) |>
    mutate(
      score      = as.numeric(score),
      score_type = recode(
        score_type,
        mcherry_score = "Human Count",
        model_count   = "Model Count"
      ),
      is_untreated = treatment_clean == "untreated" | concentration == 0
    ) |>
    group_by(model_treatment, score_type) |>
    mutate(
      untreated_mean     = mean(score[is_untreated], na.rm = TRUE),
      untreated_sd       = sd(score[is_untreated],   na.rm = TRUE),
      untreated_n        = sum(is_untreated & !is.na(score)),
      hspc_abundance_pct = if_else(
        is.finite(untreated_mean) & untreated_mean != 0,
        100 * score / untreated_mean,
        NA_real_
      )
    ) |>
    ungroup()
}

summarise_percent_hspc <- function(plot_df) {
  plot_df |>
    group_by(across(any_of(c(
      "model_treatment", "treatment", "concentration",
      "score_type", "is_untreated"
    )))) |>
    summarise(
      mean_pct = mean(hspc_abundance_pct, na.rm = TRUE),
      sd_pct   = sd(hspc_abundance_pct,   na.rm = TRUE),
      n        = sum(!is.na(hspc_abundance_pct)),
      se_pct   = sd_pct / sqrt(n),
      .groups  = "drop"
    )
}

# Safe dr4pl wrapper — returns NULL on error or non-convergence.
try_dr4pl <- function(...) {
  fit <- tryCatch(
    suppressWarnings(dr4pl::dr4pl(..., failure.message = FALSE)),
    error = function(e) NULL
  )
  # dr4pl sets fit$convergence = FALSE when it hits Hill bounds (degenerate fit)
  if (is.null(fit) || isFALSE(fit$convergence)) return(NULL)
  fit
}

fit_dr4pl_response_curve <- function(fit_df, return_info = FALSE) {
  fit_df <- fit_df |>
    filter(
      is.finite(concentration),
      concentration > 0,
      is.finite(hspc_abundance_pct)
    )

  if (nrow(fit_df) < 4L || n_distinct(fit_df$concentration) < 4L) {
    if (return_info) {
      return(list(
        fit = NULL,
        method_init = NA_character_,
        method_robust = NA_character_,
        fit_used = "not fit: fewer than 4 distinct positive doses"
      ))
    }
    return(NULL)
  }

  for (loss in c("squared", "Huber", "Tukey")) {
    fit <- try_dr4pl(
      dose          = fit_df$concentration,
      response      = fit_df$hspc_abundance_pct,
      trend         = "decreasing",
      method.init   = "Mead",
      method.robust = loss
    )

    if (!is.null(fit)) {
      if (return_info) {
        return(list(
          fit = fit,
          method_init = "Mead",
          method_robust = loss,
          fit_used = paste("Mead initialization +", loss, "loss")
        ))
      }
      return(fit)
    }
  }

  fit <- try_dr4pl(
    dose          = fit_df$concentration,
    response      = fit_df$hspc_abundance_pct,
    trend         = "decreasing",
    method.init   = "logistic",
    method.robust = "Tukey"
  )

  if (return_info) {
    return(list(
      fit = fit,
      method_init = if (!is.null(fit)) "logistic" else NA_character_,
      method_robust = if (!is.null(fit)) "Tukey" else NA_character_,
      fit_used = if (!is.null(fit)) {
        "logistic initialization + Tukey loss"
      } else {
        "not fit: all fitting attempts failed"
      }
    ))
  }

  fit
}
empty_drc_prediction_df <- function() {
  tibble(concentration = numeric(), fit = numeric(),
         lwr = numeric(), upr = numeric(), x_log = numeric())
}

predict_dr4pl_response_curve <- function(fit, dose_range, n = 200) {
  if (is.null(fit) || length(dose_range) != 2 ||
      any(!is.finite(dose_range)) || any(dose_range <= 0))
    return(empty_drc_prediction_df())

  # MeanResponse.dr4pl() ignores any `x` argument and always predicts on the
  # original data doses. To predict at a new grid we must use the numeric/theta
  # method: MeanResponse(theta = coef(fit), x = new_doses).
  # Formula: θ[1] + (θ[4]-θ[1]) / (1 + (x/θ[2])^θ[3])
  # θ = c(UpperLimit, IC50, Slope, LowerLimit)
  new_doses <- exp(seq(log(dose_range[1]), log(dose_range[2]), length.out = n))

  fitted_vals <- tryCatch(
    dr4pl::MeanResponse(coef(fit), x = new_doses),
    error = function(e) NULL
  )

  if (is.null(fitted_vals)) return(empty_drc_prediction_df())

  # dr4pl does not expose a curve-level confidence interval from MeanResponse;
  # set lwr/upr to NA so the ribbon layer is simply skipped downstream.
  tibble(
    concentration = new_doses,
    fit           = as.numeric(fitted_vals),
    lwr           = NA_real_,
    upr           = NA_real_,
    x_log         = log10(new_doses)
  )
}

# group_modify passes only non-key columns in `df`; keys (model_treatment,
# score_type) are in `keys`. Pass `df` directly — it already contains exactly
# that group's rows.
make_drc_prediction_df <- function(plot_df, n = 200) {
  plot_df |>
    filter(!is_untreated,
           is.finite(concentration), concentration > 0,
           is.finite(hspc_abundance_pct)) |>
    group_by(model_treatment, score_type) |>
    group_modify(function(df, keys) {
      dose_range <- range(df$concentration, na.rm = TRUE)
      fit        <- fit_dr4pl_response_curve(fit_df = df)
      predict_dr4pl_response_curve(fit = fit, dose_range = dose_range, n = n)
    }) |>
    ungroup()
}

compute_percent_hspc_signal_metrics <- function(
    plot_df,
    signal_metric = c("signal_over_se", "snr")
) {
  signal_metric <- match.arg(signal_metric)

  plot_df |>
    filter(!is_untreated) |>
    group_by(model_treatment, treatment, concentration, score_type) |>
    summarise(
      treated_mean   = mean(score, na.rm = TRUE),
      treated_sd     = sd(score,   na.rm = TRUE),
      treated_n      = sum(!is.na(score)),
      untreated_mean = first(untreated_mean),
      untreated_sd   = first(untreated_sd),
      untreated_n    = first(untreated_n),
      signal         = treated_mean - untreated_mean,
      abs_signal     = abs(signal),
      pooled_sd = sqrt(
        ((treated_n - 1) * treated_sd^2 + (untreated_n - 1) * untreated_sd^2) /
          (treated_n + untreated_n - 2)
      ),
      snr            = abs_signal / pooled_sd,
      signal_over_se = abs_signal / sqrt(
        treated_sd^2 / treated_n + untreated_sd^2 / untreated_n
      ),
      .groups = "drop"
    ) |>
    mutate(
      signal_value = if (signal_metric == "signal_over_se") signal_over_se else snr,
      signal_label = if_else(is.finite(signal_value),
                             sprintf("%.1f", signal_value), "NA"),
      x_log = log10(concentration)
    )
}

make_treated_x_scale <- function(drug_df, digits = 3) {
  treated_concs <- drug_df |>
    filter(!is_untreated, is.finite(concentration), concentration > 0) |>
    pull(concentration) |>
    unique() |>
    sort()

  if (length(treated_concs) == 0) stop("No positive treated concentrations found.")

  labels <- formatC(treated_concs, format = "f", digits = digits)
  labels <- sub("\\.?0+$", "", labels)

  list(
    breaks     = treated_concs,
    breaks_log = log10(treated_concs),
    labels     = labels,
    limits     = range(log10(treated_concs), na.rm = TRUE)
  )
}

plot_single_percent_hspc_drc_with_signal <- function(
    plot_df,
    drug,
    signal_metric          = c("signal_over_se", "snr"),
    point_jitter_width_log = 0.025,
    x_label_digits         = 3
) {
  signal_metric <- match.arg(signal_metric)

  plot_df_use <- plot_df |>
    filter(model_treatment == drug) |>
    mutate(
      concentration      = as.numeric(concentration),
      score              = as.numeric(score),
      hspc_abundance_pct = as.numeric(hspc_abundance_pct),
      x_log              = log10(concentration)
    )

  if (nrow(plot_df_use) == 0L) stop("No rows found for drug: ", drug)

  x_scale        <- make_treated_x_scale(plot_df_use, digits = x_label_digits)
  tile_width_log <- make_log_tile_width(x_scale$breaks_log)
  shared_x_lim   <- c(x_scale$limits[1] - tile_width_log / 2,
                      x_scale$limits[2] + tile_width_log / 2)

  treated_points <- plot_df_use |>
    filter(!is_untreated, is.finite(concentration), concentration > 0,
           is.finite(hspc_abundance_pct))

  response_summary <- summarise_percent_hspc(treated_points) |>
    filter(!is_untreated) |>
    mutate(x_log = log10(concentration))

  curve_predictions <- make_drc_prediction_df(plot_df = treated_points)

  # Ribbon only drawn when CI columns are finite (dr4pl doesn't provide curve CI)
  curve_ribbon <- curve_predictions |>
    filter(is.finite(lwr), is.finite(upr))

  drug_response_metrics <- compute_percent_hspc_signal_metrics(
    plot_df       = plot_df_use,
    signal_metric = signal_metric
  )

  dodge_width_log <- 0.025

  response_summary <- response_summary |>
    mutate(
      x_plot = case_when(
        score_type == "Human Count" ~ x_log - dodge_width_log,
        score_type == "Model Count" ~ x_log + dodge_width_log,
        TRUE ~ x_log
      )
    )

  treated_points <- treated_points |>
    mutate(
      x_plot = case_when(
        score_type == "Human Count" ~ x_log - dodge_width_log,
        score_type == "Model Count" ~ x_log + dodge_width_log,
        TRUE ~ x_log
      )
    )

  p_counts <- ggplot() +
    geom_hline(
      yintercept = 100,
      linetype = "dashed",
      color = "grey55",
      linewidth = 0.4
    ) +
    geom_ribbon(
      data = curve_ribbon,
      aes(
        x = x_log,
        ymin = lwr,
        ymax = upr,
        fill = score_type
      ),
      alpha = 0.25,
      color = NA
    ) +
    geom_line(
      data = curve_predictions,
      aes(
        x = x_log,
        y = fit,
        color = score_type
      ),
      linewidth = 1,
      na.rm = TRUE
    ) +
    geom_point(
      data = treated_points,
      aes(
        x = x_plot,
        y = hspc_abundance_pct,
        fill = score_type
      ),
      position = position_jitter(
        width = point_jitter_width_log,
        height = 0
      ),
      shape = 21,
      color = "black",
      stroke = 0.35,
      alpha = 0.40,
      size = 2
    ) +
    geom_errorbar(
      data = response_summary,
      aes(
        x = x_plot,
        ymin = mean_pct - se_pct,
        ymax = mean_pct + se_pct,
        color = score_type
      ),
      width = 0.018,
      linewidth = 0.75
    ) +
    geom_point(
      data = response_summary,
      aes(
        x = x_plot,
        y = mean_pct,
        color = score_type
      ),
      shape = 17,
      size = 2.8
    ) +
    scale_x_continuous(
      breaks = x_scale$breaks_log,
      labels = x_scale$labels,
      limits = shared_x_lim,
      expand = expansion(mult = c(0.03, 0.03))
    ) +
    labs(
      title = drug,
      x = NULL,
      y = "HSPC abundance (% untreated)",
      color = NULL,
      fill = NULL
    ) +
    guides(fill = "none") +
    theme(
      legend.position = "right"
      )

  p_signal_heatmap <- ggplot(
    drug_response_metrics,
    aes(x = x_log, y = score_type, fill = signal_value)
  ) +
    geom_tile(color = "white", linewidth = 0.4,
              width = tile_width_log, height = 0.9) +
    geom_text(aes(label = signal_label), size = 3) +
    scale_x_continuous(
      breaks = x_scale$breaks_log, labels = x_scale$labels,
      limits = shared_x_lim, expand = expansion(mult = c(0.03, 0.03))
    ) +
    labs(x    = "Concentration (uM)", y = NULL,
         fill = if (signal_metric == "signal_over_se") "|Signal| / SE" else "SNR") +
    theme(legend.position  = "bottom",
          axis.text.x      = element_text(angle = 45, hjust = 1),
          axis.text.y      = element_text(size = 9),
          strip.text       = element_blank(),
          strip.background = element_blank(),
          plot.margin      = margin(t = -8, r = 5, b = 5, l = 5))

  combined_plot <- p_counts / p_signal_heatmap +
    plot_layout(heights = c(2.5, 0.75), guides = "collect") &
    theme(legend.position = "bottom")

  list(
    drug              = drug,
    plot              = combined_plot,
    metrics           = drug_response_metrics,
    response_summary  = response_summary,
    curve_predictions = curve_predictions,
    curve_ribbon      = curve_ribbon,
    raw_plot          = p_counts,
    signal_heatmap    = p_signal_heatmap,
    x_breaks          = x_scale$breaks,
    x_breaks_log      = x_scale$breaks_log,
    x_labels          = x_scale$labels
  )
}
plot_each_percent_hspc_drc_with_signal <- function(
    plot_df,
    treatment_list         = NULL,
    signal_metric          = c("signal_over_se", "snr"),
    point_jitter_width_log = 0.025,
    x_label_digits         = 3
) {
  signal_metric <- match.arg(signal_metric)

  if (is.null(treatment_list)) {
    treatment_list <- plot_df |>
      distinct(model_treatment) |> pull(model_treatment) |> sort()
  }

  out <- map(treatment_list, function(drug) {
    plot_single_percent_hspc_drc_with_signal(
      plot_df                = plot_df,
      drug                   = drug,
      signal_metric          = signal_metric,
      point_jitter_width_log = point_jitter_width_log,
      x_label_digits         = x_label_digits
    )
  })
  names(out) <- treatment_list
  out
}

save_each_percent_hspc_drc_plot <- function(
    drug_plot_list,
    output_dir,
    width = 7, height = 6, dpi = 300, device = "png"
) {
  output_dir <- path_expand(output_dir)
  dir_create(output_dir)

  iwalk(drug_plot_list, function(x, drug) {
    ggsave(
      filename = path(output_dir, paste0(drug, "_percent_hspc_drc_signal.", device)),
      plot = x$plot, width = width, height = height, dpi = dpi
    )
  })

  invisible(output_dir)
}

percent_hspc_plot_df <- make_percent_hspc_plot_df(
  treatment_counts_df = chem_screen_treatment_counts_df
)

percent_hspc_drug_plot_list <- plot_each_percent_hspc_drc_with_signal(
  plot_df        = percent_hspc_plot_df,
  treatment_list = c(
    "ibrutinib", "gilteritinib", "quizartinib", "crenolanib", "dactinomycin"
  ),
  signal_metric = "signal_over_se"
)

all_percent_hspc_drug_metrics <- imap_dfr(
  percent_hspc_drug_plot_list,
  ~ .x$metrics |> mutate(plot_drug = .y)
)

all_percent_hspc_drug_metrics

percent_hspc_drug_plot_list$ibrutinib$plot
percent_hspc_drug_plot_list$gilteritinib$plot

output_pdf <- path_expand(
  "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/inference/own_methods/full_pipeline/treat_untreat_inf_alt_rot/drug_response_plots/all_percent_hspc_drc_signal_plots.pdf"
)

dir_create(path_dir(output_pdf))

pdf(file = output_pdf, width = 7, height = 6, onefile = TRUE)
for (drug in names(percent_hspc_drug_plot_list)) {
  print(percent_hspc_drug_plot_list[[drug]]$plot)
}
dev.off()

g <- chem_screen_treatment_counts_df |>
  filter(treatment == "ibrutinib") |>
  mutate(count = tp + fp)

plot(g$mcherry_score, g$count)

make_no_signal_plot <- function(x) {
  x$raw_plot +
    labs(x = "Concentration (uM)") +
    theme_x30 +
    theme(
      legend.position = "inside",
      legend.position.inside = c(0.98, 0.98),
      legend.justification = c(1, 1),
      legend.direction = "horizontal",
      legend.background = element_rect(
        fill = scales::alpha("white", 0.7),
        color = NA
      ),
      legend.key = element_blank()
    )
}
ibrutinib_simple_plot <- make_no_signal_plot(percent_hspc_drug_plot_list$ibrutinib) +
  labs(title=NULL, subtitle=NULL)


closest_ibrutinib_examples_nonzero_reps <- chem_screen_treatment_counts_df |>
  dplyr::mutate(
    concentration = as.numeric(concentration),
    treatment_clean = stringr::str_to_lower(treatment),
    model_count = as.numeric(tp) + as.numeric(fp),
    dose_group = dplyr::case_when(
      treatment_clean == "untreated" | concentration == 0 ~ "untreated",
      dplyr::near(concentration, 3.333, tol = 0.01) ~ "3.333",
      dplyr::near(concentration, 10, tol = 0.01) ~ "10",
      TRUE ~ NA_character_
    )
  ) |>
  dplyr::filter(
    model_treatment == "ibrutinib",
    !is.na(dose_group),
    is.finite(model_count)
  ) |>
  dplyr::group_by(dose_group) |>
  dplyr::mutate(
    mean_model_count = mean(model_count, na.rm = TRUE)  # includes zeros
  ) |>
  dplyr::filter(
    model_count > 0  # only removes zeros from possible representative images
  ) |>
  dplyr::mutate(
    abs_diff_from_mean = abs(model_count - mean_model_count)
  ) |>
  dplyr::slice_min(
    order_by = abs_diff_from_mean,
    n = 1,
    with_ties = FALSE
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    factor(dose_group, levels = c("untreated", "3.333", "10"))
  ) |>
  dplyr::select(
    dose_group,
    root_name,
    model_treatment,
    treatment,
    concentration,
    model_count,
    mean_model_count,
    abs_diff_from_mean,
    tp,
    fp,
    mcherry_score
  )

closest_ibrutinib_examples_nonzero_reps

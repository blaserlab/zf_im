# bwb reviewed

# Ibrutinib dose-response plot normalized to its untreated HSPC abundance.
#
# Normalization: each score is expressed as % of ibrutinib's mean untreated
# value, separately for each score type (Human Count, Model Count).
# Dose-response curves are fit only to positive treated concentrations using
# raw replicate values.

# ---- helper functions: data prep ------------------------------------------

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

make_treated_x_scale <- function(drug_df, digits = 3) {
  treated_concs <- drug_df |>
    filter(!is_untreated, is.finite(concentration), concentration > 0) |>
    pull(concentration) |>
    unique() |>
    sort()

  stopifnot("No positive treated concentrations found" = length(treated_concs) > 0)

  labels <- formatC(treated_concs, format = "f", digits = digits)
  labels <- sub("\\.?0+$", "", labels)

  list(
    breaks     = treated_concs,
    breaks_log = log10(treated_concs),
    labels     = labels,
    limits     = range(log10(treated_concs), na.rm = TRUE)
  )
}

make_log_tile_width <- function(x_log, width_fraction = 0.85) {
  x_log <- sort(unique(x_log[is.finite(x_log)]))
  stopifnot("Need at least 2 distinct doses to space tiles" = length(x_log) > 1)
  min(diff(x_log)) * width_fraction
}

# ---- helper functions: dr4pl dose-response model ---------------------------

# Single deterministic 4-parameter logistic fit (Mead init, least-squares
# loss). Stops loudly if dr4pl fails to converge rather than silently
# producing an empty curve.
fit_dr4pl_response_curve <- function(fit_df) {
  fit <- dr4pl::dr4pl(
    dose          = fit_df$concentration,
    response      = fit_df$hspc_abundance_pct,
    trend         = "decreasing",
    method.init   = "Mead",
    method.robust = "squared"
  )
  stopifnot("dr4pl fit did not converge" = isTRUE(fit$convergence))
  fit
}

predict_dr4pl_response_curve <- function(fit, dose_range, n = 200) {
  # MeanResponse.dr4pl() ignores any `x` argument and always predicts on the
  # original data doses. To predict at a new grid we must use the numeric/theta
  # method: MeanResponse(theta = coef(fit), x = new_doses).
  # Formula: θ[1] + (θ[4]-θ[1]) / (1 + (x/θ[2])^θ[3])
  # θ = c(UpperLimit, IC50, Slope, LowerLimit)
  new_doses <- exp(seq(log(dose_range[1]), log(dose_range[2]), length.out = n))

  # dr4pl does not expose a curve-level confidence interval from MeanResponse;
  # lwr/upr stay NA so the ribbon layer is simply skipped downstream.
  tibble(
    concentration = new_doses,
    fit           = as.numeric(dr4pl::MeanResponse(coef(fit), x = new_doses)),
    lwr           = NA_real_,
    upr           = NA_real_,
    x_log         = log10(new_doses)
  )
}

# group_modify passes only non-key columns in `df`; keys (model_treatment,
# score_type) are in `keys`. Pass `df` directly -- it already contains exactly
# that group's rows.
make_drc_prediction_df <- function(plot_df, n = 200) {
  plot_df |>
    filter(!is_untreated,
           is.finite(concentration), concentration > 0,
           is.finite(hspc_abundance_pct)) |>
    group_by(model_treatment, score_type) |>
    group_modify(function(df, keys) {
      predict_dr4pl_response_curve(
        fit        = fit_dr4pl_response_curve(fit_df = df),
        dose_range = range(df$concentration, na.rm = TRUE),
        n          = n
      )
    }) |>
    ungroup()
}

# ---- helper functions: statistics -------------------------------------------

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

compute_percent_hspc_signal_metrics <- function(plot_df) {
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
      signal_label = sprintf("%.1f", signal_over_se),
      x_log        = log10(concentration)
    )
}

# ---- helper functions: plot -------------------------------------------------

make_percent_hspc_drc_signal_plot <- function(
    treated_points, response_summary, curve_predictions, drug_response_metrics,
    x_scale, shared_x_lim, tile_width_log,
    dodge_width_log = 0.025, point_jitter_width_log = 0.025, drug = NULL
) {
  curve_ribbon <- curve_predictions |>
    filter(is.finite(lwr), is.finite(upr))

  p_counts <- ggplot() +
    geom_hline(
      yintercept = 100,
      linetype = "dashed",
      color = "grey55",
      linewidth = 0.4
    ) +
    geom_ribbon(
      data = curve_ribbon,
      aes(x = x_log, ymin = lwr, ymax = upr, fill = score_type),
      alpha = 0.25,
      color = NA
    ) +
    geom_line(
      data = curve_predictions,
      aes(x = x_log, y = fit, color = score_type),
      linewidth = 1,
      na.rm = TRUE
    ) +
    geom_point(
      data = treated_points,
      aes(x = x_plot, y = hspc_abundance_pct, fill = score_type),
      position = position_jitter(width = point_jitter_width_log, height = 0),
      shape = 21,
      color = "black",
      stroke = 0.35,
      alpha = 0.40,
      size = 2
    ) +
    geom_errorbar(
      data = response_summary,
      aes(x = x_plot, ymin = mean_pct - se_pct, ymax = mean_pct + se_pct, color = score_type),
      width = 0.018,
      linewidth = 0.75
    ) +
    geom_point(
      data = response_summary,
      aes(x = x_plot, y = mean_pct, color = score_type),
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
    theme(legend.position = "right")

  p_signal_heatmap <- ggplot(
    drug_response_metrics,
    aes(x = x_log, y = score_type, fill = signal_over_se)
  ) +
    geom_tile(color = "white", linewidth = 0.4,
              width = tile_width_log, height = 0.9) +
    geom_text(aes(label = signal_label), size = 3) +
    scale_x_continuous(
      breaks = x_scale$breaks_log, labels = x_scale$labels,
      limits = shared_x_lim, expand = expansion(mult = c(0.03, 0.03))
    ) +
    labs(x = "Concentration (uM)", y = NULL, fill = "|Signal| / SE") +
    theme(legend.position  = "bottom",
          axis.text.x      = element_text(angle = 45, hjust = 1),
          axis.text.y      = element_text(size = 9),
          strip.text       = element_blank(),
          strip.background = element_blank(),
          plot.margin      = margin(t = -8, r = 5, b = 5, l = 5))

  combined_plot <- (p_counts / p_signal_heatmap) +
    plot_layout(heights = c(2.5, 0.75), guides = "collect") &
    theme(legend.position = "bottom")

  list(plot = combined_plot, raw_plot = p_counts, signal_heatmap = p_signal_heatmap)
}

make_no_signal_plot <- function(raw_plot) {
  raw_plot +
    labs(title = NULL, subtitle = NULL, x = "Concentration (uM)") +
    theme_x30 +
    theme(
      legend.position = "inside",
      legend.position.inside = c(0.98, 0.98),
      legend.justification = c(1, 1),
      legend.direction = "horizontal",
      legend.background = element_rect(fill = scales::alpha("white", 0.7), color = NA),
      legend.key = element_blank()
    )
}

# ---- prepare data ------------------------------------------------------

percent_hspc_plot_df <- make_percent_hspc_plot_df(chem_screen_treatment_counts_df)

ibrutinib_plot_df <- percent_hspc_plot_df |>
  filter(model_treatment == "ibrutinib") |>
  mutate(
    concentration      = as.numeric(concentration),
    score              = as.numeric(score),
    hspc_abundance_pct = as.numeric(hspc_abundance_pct),
    x_log              = log10(concentration)
  )

ibrutinib_x_scale <- make_treated_x_scale(ibrutinib_plot_df)
ibrutinib_tile_width_log <- make_log_tile_width(ibrutinib_x_scale$breaks_log)
ibrutinib_shared_x_lim <- c(
  ibrutinib_x_scale$limits[1] - ibrutinib_tile_width_log / 2,
  ibrutinib_x_scale$limits[2] + ibrutinib_tile_width_log / 2
)

ibrutinib_dodge_width_log <- 0.025

# score types are dodged symmetrically around each dose's x position
ibrutinib_treated_points <- ibrutinib_plot_df |>
  filter(!is_untreated, is.finite(concentration), concentration > 0,
         is.finite(hspc_abundance_pct)) |>
  mutate(
    x_plot = case_when(
      score_type == "Human Count" ~ x_log - ibrutinib_dodge_width_log,
      score_type == "Model Count" ~ x_log + ibrutinib_dodge_width_log,
      TRUE ~ x_log
    )
  )

# ---- model: dr4pl dose-response curves ----------------------------------

ibrutinib_curve_predictions <- make_drc_prediction_df(plot_df = ibrutinib_treated_points)

# ---- statistics ----------------------------------------------------------

ibrutinib_response_summary <- summarise_percent_hspc(ibrutinib_treated_points) |>
  filter(!is_untreated) |>
  mutate(
    x_log = log10(concentration),
    x_plot = case_when(
      score_type == "Human Count" ~ x_log - ibrutinib_dodge_width_log,
      score_type == "Model Count" ~ x_log + ibrutinib_dodge_width_log,
      TRUE ~ x_log
    )
  )

ibrutinib_signal_metrics <- compute_percent_hspc_signal_metrics(ibrutinib_plot_df)

# Representative images per dose group, closest to that group's mean model
# count (for picking example crops; zero-count rows excluded as candidates).
closest_ibrutinib_examples_nonzero_reps <- chem_screen_treatment_counts_df |>
  filter(model_treatment == "ibrutinib") |>
  mutate(
    concentration = as.numeric(concentration),
    treatment_clean = str_to_lower(treatment),
    model_count = as.numeric(tp) + as.numeric(fp),
    dose_group = case_when(
      treatment_clean == "untreated" | concentration == 0 ~ "untreated",
      near(concentration, 3.333, tol = 0.01) ~ "3.333",
      near(concentration, 10, tol = 0.01) ~ "10",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(dose_group), is.finite(model_count)) |>
  mutate(dose_group = factor(dose_group, levels = c("untreated", "3.333", "10"))) |>
  group_by(dose_group) |>
  # mean includes zero-count replicates
  mutate(mean_model_count = mean(model_count, na.rm = TRUE)) |>
  filter(model_count > 0) |>
  mutate(abs_diff_from_mean = abs(model_count - mean_model_count)) |>
  slice_min(order_by = abs_diff_from_mean, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(dose_group) |>
  select(
    dose_group, root_name, model_treatment, treatment, concentration,
    model_count, mean_model_count, abs_diff_from_mean, tp, fp, mcherry_score
  )

closest_ibrutinib_examples_nonzero_reps

# ---- plot ------------------------------------------------------------------

ibrutinib_drc_signal_plot <- make_percent_hspc_drc_signal_plot(
  treated_points         = ibrutinib_treated_points,
  response_summary       = ibrutinib_response_summary,
  curve_predictions      = ibrutinib_curve_predictions,
  drug_response_metrics  = ibrutinib_signal_metrics,
  x_scale                = ibrutinib_x_scale,
  shared_x_lim           = ibrutinib_shared_x_lim,
  tile_width_log         = ibrutinib_tile_width_log,
  dodge_width_log        = ibrutinib_dodge_width_log,
  drug                   = "ibrutinib"
)

# Dose-response panel only (no signal heatmap), restyled for fig_5_panel.R
ibrutinib_simple_plot <- ibrutinib_drc_signal_plot$raw_plot |>
  make_no_signal_plot()

ibrutinib_simple_plot

rm(
  percent_hspc_plot_df, ibrutinib_x_scale, ibrutinib_tile_width_log,
  ibrutinib_shared_x_lim, ibrutinib_dodge_width_log, ibrutinib_treated_points,
  ibrutinib_curve_predictions, ibrutinib_response_summary, ibrutinib_signal_metrics,
  ibrutinib_plot_df, ibrutinib_drc_signal_plot
)

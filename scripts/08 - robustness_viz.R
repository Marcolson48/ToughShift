# =============================================================================
# 08 - robustness_viz.R
# Renders the appendix robustness / heterogeneity figures used in the manuscript.
# Every appendix figure is the hour-into-shift discretion curve for traffic citations
# (the *_neg_total model) under an alternative specification.
#
# Inputs : results/robustness_*.rds              (from 05, 06)
#          results/heterogeneity_officer_stops.rds (from 07)
# Outputs: results/appendix_listwise_delete.pdf
#          results/appendix_late_bound.pdf
#          results/appendix_early_bound.pdf
#          results/appendix_inference_7_day.pdf
#          results/appendix_inference_14_day.pdf
#          results/appendix_lagged_cfs.pdf
#          results/appendix_heterogeneity_officer.pdf
# =============================================================================

library(tidyverse)

out_dir <- "results/figures"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# shared theme matching the main analysis figures
base_theme <- theme_bw(base_size = 10, base_family = "serif") +
  theme(
    panel.grid.major = element_line(color = "grey85", linetype = "dotted"),
    panel.grid.minor = element_blank(),
    legend.position  = "none",
    plot.title       = element_text(hjust = 0.5)
  )

# discretion curve (traffic stops) for one robustness specification
plot_stops_curve <- function(results, prefix, title_label) {
  model_name <- paste0(prefix, "neg_total")

  hourly <- results %>%
    filter(model == model_name,
           !param %in% c("Adj.R2", "Within.R2", "N", "total", "lag_total")) %>%
    mutate(hour = parse_number(param))

  # reference hour 5 fixed at zero
  ref_row <- tibble(model = model_name, param = "hour_into_shift::5",
                    estimate = 0, se = 0, hour = 5)
  hourly <- bind_rows(hourly, ref_row)

  ggplot(hourly, aes(x = hour)) +
    geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
    geom_errorbar(aes(ymin = estimate - 1.96 * se, ymax = estimate + 1.96 * se),
                  width = 0.25, color = "black") +
    geom_line(aes(y = estimate), color = "black", linewidth = 0.4) +
    geom_point(aes(y = estimate), shape = 16, size = 2) +
    scale_x_continuous(breaks = 1:10) +
    labs(x = "Shift Hour", y = "Traffic Citation Frequency", title = title_label) +
    base_theme
}

# =============================================================================
# ONE APPENDIX FIGURE PER ROBUSTNESS SPECIFICATION
# fig_name (= manuscript filename stem) -> {data, model prefix, plot title}
# =============================================================================

robustness_specs <- list(
  listwise_delete = list(
    data   = readRDS("results/robustness_listwise_deletion.rds"),
    prefix = "ld_",
    title  = "Listwise Deletion"
  ),
  late_bound = list(
    data   = readRDS("results/robustness_worst_case_bounds.rds") %>%
               filter(grepl("^wc_late_", model)),
    prefix = "wc_late_",
    title  = "Upper Bound: End of Shift"
  ),
  early_bound = list(
    data   = readRDS("results/robustness_worst_case_bounds.rds") %>%
               filter(grepl("^wc_early_", model)),
    prefix = "wc_early_",
    title  = "Lower Bound: Beginning of Shift"
  ),
  inference_7_day = list(
    data   = readRDS("results/robustness_rolling_7day.rds"),
    prefix = "roll7_",
    title  = "Rolling 7-Day Lookback"
  ),
  inference_14_day = list(
    data   = readRDS("results/robustness_rolling_14day.rds"),
    prefix = "roll14_",
    title  = "Rolling 14-Day Lookback"
  ),
  lagged_cfs = list(
    data   = readRDS("results/robustness_lagged_final_summary.rds") %>%
               rename(estimate = mean, se = se_total) %>%
               mutate(model = paste0("lagged_", model)),
    prefix = "lagged_",
    title  = "Lagged CFS Control"
  )
)

for (fig_name in names(robustness_specs)) {
  spec <- robustness_specs[[fig_name]]
  p <- plot_stops_curve(spec$data, spec$prefix, spec$title)
  ggsave(file.path(out_dir, paste0("appendix_", fig_name, ".pdf")),
         plot = p, width = 6, height = 5, bg = "white")
  cat("Wrote appendix_", fig_name, ".pdf\n", sep = "")
}

# =============================================================================
# OFFICER HETEROGENEITY (faceted traffic-stop curves by activity tercile)
# =============================================================================

het_results <- readRDS("results/heterogeneity_officer_stops.rds")

tercile_levels <- c("very low", "low", "med-low", "med", "med-high", "high", "very high")
tercile_labels <- c("<50", "50-99", "100-249", "250-499", "500-999", "1000-1999", "2000+")

het_hourly <- het_results %>%
  filter(grepl("neg_total$", model),
         !param %in% c("Adj.R2", "Within.R2", "N", "total")) %>%
  mutate(
    hour    = parse_number(param),
    tercile = factor(tercile, levels = tercile_levels, labels = tercile_labels)
  )

het_ref <- distinct(het_hourly, tercile) %>%
  mutate(param = "hour_into_shift::5", estimate = 0, se = 0, hour = 5)

het_hourly <- bind_rows(het_hourly, het_ref)

het_fig <- ggplot(het_hourly, aes(x = hour)) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
  geom_errorbar(aes(ymin = estimate - 1.96 * se, ymax = estimate + 1.96 * se),
                width = 0.25, color = "black") +
  geom_line(aes(y = estimate), color = "black", linewidth = 0.4) +
  geom_point(aes(y = estimate), shape = 16, size = 1.5) +
  scale_x_continuous(breaks = 1:10) +
  facet_wrap(~tercile, ncol = 4, scales = "free_y") +
  labs(x = "Shift Hour", y = "Traffic Citation Frequency",
       title = "Officer Heterogeneity: Traffic Citations by Total Activity") +
  base_theme +
  theme(strip.text = element_text(size = 8))

ggsave(file.path(out_dir, "appendix_heterogeneity_officer.pdf"),
       plot = het_fig, width = 12, height = 7, bg = "white")
cat("Wrote appendix_heterogeneity_officer.pdf\n")

cat("\nDone. 7 appendix figures written to ", out_dir, "/\n", sep = "")

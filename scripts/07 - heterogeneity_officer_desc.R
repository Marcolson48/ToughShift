# Investigates results across officers with different levels of total traffic stop activity

library(dplyr)
library(tidyr)
library(fixest)
library(tibble)

fixest::setFixest_nthreads(1)

safe_feols <- function(formula, data, ...) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0L) return(NULL)
  tryCatch(fixest::feols(formula, data = data, lean = TRUE, ...),
           error = function(e) NULL)
}

pull_terms <- function(mod, wanted) {
  if (is.null(mod)) return(tibble(term = character(), estimate = numeric(), se = numeric(), pval = numeric()))
  cf <- stats::coef(mod)
  se <- tryCatch(fixest::se(mod), error = function(e) rep(NA_real_, length(cf)))
  pv <- tryCatch(fixest::pvalue(mod), error = function(e) rep(NA_real_, length(cf)))
  keep <- names(cf) %in% wanted
  if (!any(keep)) return(tibble(term = character(), estimate = numeric(), se = numeric(), pval = numeric()))
  tibble(term = names(cf)[keep], estimate = unname(cf[keep]), se = unname(se[keep]), pval = unname(pv[keep]))
}

pull_gof <- function(mod, model_name) {
  if (is.null(mod)) {
    return(tibble(model = character(), param = character(),
                  estimate = numeric(), se = numeric()))
  }
  N <- tryCatch(stats::nobs(mod), error = function(e) NA_real_)
  AdjR2 <- tryCatch(fixest::r2(mod, type = "ar2"), error = function(e) NA_real_)
  Wr2 <- tryCatch(fixest::r2(mod, type = "wr2"), error = function(e) NA_real_)

  tibble(
    model = model_name,
    param = c("N", "Adj.R2", "Within.R2"),
    estimate = c(N, AdjR2, Wr2),
    se = NA_real_
  )
}

run_core_models <- function(df, prefix = "") {
  # create overlap datasets
  df_overlap <- df %>%
    filter(hour %in% c(5L, 6L, 14L, 15L, 22L, 23L)) %>%
    mutate(
      end_shift = as.integer(
        (shift == 1 & hour %in% c(14L, 15L)) |
          (shift == 2 & hour %in% c(22L, 23L)) |
          (shift == 3 & hour %in% c(5L, 6L))
      ),
      early_end = as.integer((shift == 1 & hour == 14L) | (shift == 2 & hour == 22L) | (shift == 3 & hour == 5L)),
      late_end = as.integer((shift == 1 & hour == 15L) | (shift == 2 & hour == 23L) | (shift == 3 & hour == 6L))
    )

  df_overlap2 <- df_overlap %>%
    group_by(officer) %>%
    filter(n_distinct(shift) > 1L) %>%
    ungroup()

  df_early <- df %>%
    filter(
      !(shift == 1 & hour > 14L),
      !(shift == 2 & (hour > 22L | hour < 2L)),
      !(shift == 3 & hour > 5L & hour < 10L)
    ) %>%
    mutate(early_end = as.integer((shift == 1 & hour == 14L) | (shift == 2 & hour == 22L) | (shift == 3 & hour == 5L)))

  df_late <- df %>%
    filter(
      !(shift == 1 & hour > 15L),
      !(shift == 2 & (hour > 23L | hour < 2L)),
      !(shift == 3 & hour > 6L & hour < 11L)
    ) %>%
    mutate(late_end = as.integer((shift == 1 & hour == 15L) | (shift == 2 & hour == 23L) | (shift == 3 & hour == 6L)))

  # traffic stops models
  neg_total <- safe_feols(num_stops ~ i(hour_into_shift, ref = 5) + total |
                            officer + fe_dwh + fe_dm + fe_dws,
                          data = df, cluster = "officer")

  single_early <- safe_feols(num_stops ~ early_end + total |
                               officer + fe_dw + fe_dm + fe_dws,
                             data = df_early, cluster = "officer")

  single_late <- safe_feols(num_stops ~ late_end + total |
                              officer + fe_dw + fe_dm + fe_dws,
                            data = df_late, cluster = "officer")

  treat <- safe_feols(num_stops ~ end_shift + total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap, cluster = "officer")

  treat2 <- safe_feols(num_stops ~ end_shift + total |
                         officer + fe_dwh + fe_dm + fe_dws,
                       data = df_overlap2, cluster = "officer")

  # civil violations models
  civ_early <- safe_feols(civ_per_stop ~ early_end + total |
                            officer + fe_dw + fe_dm + fe_dws,
                          data = df_early, cluster = "officer")

  civ_late <- safe_feols(civ_per_stop ~ late_end + total |
                           officer + fe_dw + fe_dm + fe_dws,
                         data = df_late, cluster = "officer")

  civ2 <- safe_feols(civ_per_stop ~ end_shift + total |
                       officer + fe_dwh + fe_dm + fe_dws,
                     data = df_overlap, cluster = "officer")

  civ3 <- safe_feols(civ_per_stop ~ end_shift + total |
                       officer + fe_dwh + fe_dm + fe_dws,
                     data = df_overlap2, cluster = "officer")

  # criminal violations models
  crim_early <- safe_feols(crim_per_stop ~ early_end + total |
                             officer + fe_dw + fe_dm + fe_dws,
                           data = df_early, cluster = "officer")

  crim_late <- safe_feols(crim_per_stop ~ late_end + total |
                            officer + fe_dw + fe_dm + fe_dws,
                          data = df_late, cluster = "officer")

  crim2 <- safe_feols(crim_per_stop ~ end_shift + total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap, cluster = "officer")

  crim3 <- safe_feols(crim_per_stop ~ end_shift + total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap2, cluster = "officer")

  # extract results
  hrs <- paste0("hour_into_shift::", setdiff(1:10, 5))

  gof_res <- bind_rows(
    pull_gof(neg_total, paste0(prefix, "neg_total")),
    pull_gof(single_early, paste0(prefix, "single_early")),
    pull_gof(single_late, paste0(prefix, "single_late")),
    pull_gof(treat, paste0(prefix, "treat")),
    pull_gof(treat2, paste0(prefix, "treat2")),
    pull_gof(civ_early, paste0(prefix, "civ_early")),
    pull_gof(civ_late, paste0(prefix, "civ_late")),
    pull_gof(civ2, paste0(prefix, "civ2")),
    pull_gof(civ3, paste0(prefix, "civ3")),
    pull_gof(crim_early, paste0(prefix, "crim_early")),
    pull_gof(crim_late, paste0(prefix, "crim_late")),
    pull_gof(crim2, paste0(prefix, "crim2")),
    pull_gof(crim3, paste0(prefix, "crim3"))
  )

  res <- bind_rows(
    pull_terms(neg_total, c(hrs, "total")) %>% mutate(model = paste0(prefix, "neg_total"), param = term),
    pull_terms(single_early, c("early_end", "total")) %>% mutate(model = paste0(prefix, "single_early"), param = term),
    pull_terms(single_late, c("late_end", "total")) %>% mutate(model = paste0(prefix, "single_late"), param = term),
    pull_terms(treat, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "treat"), param = term),
    pull_terms(treat2, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "treat2"), param = term),

    pull_terms(civ_early, c("early_end", "total")) %>% mutate(model = paste0(prefix, "civ_early"), param = term),
    pull_terms(civ_late, c("late_end", "total")) %>% mutate(model = paste0(prefix, "civ_late"), param = term),
    pull_terms(civ2, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "civ2"), param = term),
    pull_terms(civ3, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "civ3"), param = term),

    pull_terms(crim_early, c("early_end", "total")) %>% mutate(model = paste0(prefix, "crim_early"), param = term),
    pull_terms(crim_late, c("late_end", "total")) %>% mutate(model = paste0(prefix, "crim_late"), param = term),
    pull_terms(crim2, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "crim2"), param = term),
    pull_terms(crim3, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "crim3"), param = term)
  ) %>%
    select(model, param, estimate, se, pval)

  # pct conversions for interpretation
  denoms <- tibble(
    model = paste0(prefix, c("single_early", "single_late", "treat", "treat2")),
    denom = c(mean(df_early$num_stops,    na.rm = TRUE),
              mean(df_late$num_stops,     na.rm = TRUE),
              mean(df_overlap$num_stops,  na.rm = TRUE),
              mean(df_overlap2$num_stops, na.rm = TRUE))
  )
  pct_res <- res %>%
    filter(param %in% c("end_shift", "early_end", "late_end")) %>%
    left_join(denoms, by = "model") %>%
    transmute(model, param = "pct_change_end_of_shift",
              estimate = 100 * estimate / denom, se = NA_real_, pval = pval)

  bind_rows(res, pct_res, gof_res)
}

# load desc iteration panel
panel <- readRDS("results/descriptives.rds")

panel <- panel %>%
  mutate(
    total_civil_vio = ifelse(is.na(total_civil_vio), 0, total_civil_vio),
    total_crim_vio = ifelse(is.na(total_crim_vio), 0, total_crim_vio),
    total = replace_na(total, 0),
    civ_per_stop = total_civil_vio / ifelse(num_stops == 0, NA_real_, num_stops),
    crim_per_stop = total_crim_vio / ifelse(num_stops == 0, NA_real_, num_stops),
    fe_dwh = interaction(district, dow, hour, drop = TRUE),
    fe_dm = interaction(district, year, month, drop = TRUE),
    fe_dws = interaction(district, shift, dow, drop = TRUE),
    fe_dw = interaction(district, dow, drop = TRUE)
  )


#  compute activity terciles

officer_stops <- panel %>%
  group_by(officer) %>%
  summarise(total_stops = sum(num_stops),
            hours = n(),
            .groups = "drop",) %>%
  mutate(
    stops_hr = total_stops / hours,
    tercile = case_when(
      total_stops >= 2000 ~ 7,
      total_stops < 2000 & total_stops >= 1000 ~ 6,
      total_stops < 1000 & total_stops >= 500 ~ 5,
      total_stops < 500 & total_stops >= 250 ~ 4,
      total_stops < 250 & total_stops >= 100 ~ 3,
      total_stops < 100 & total_stops >= 50 ~ 2,
      TRUE ~ 1),
    tercile_label = factor(tercile, levels = 1:7,
                           labels = c("very low", "low", "med-low", "med",
                                      "med-high", "high", "very high")))

cat("\nOfficer activity terciles:\n")
officer_stops %>%
  group_by(tercile_label) %>%
  summarise(
    n_officers = n(),
    stops_per_hr = mean(stops_hr),
    min_stops = min(total_stops),
    max_stops = max(total_stops),
    mean_stops = round(mean(total_stops), 1),
    median_stops = median(total_stops),
    total_stops = sum(total_stops),
    .groups = "drop"
  ) %>%
  print()

panel <- panel %>%
  left_join(officer_stops %>% select(officer, tercile, tercile_label), by = "officer")


# run models within each tercile
results_list <- list()

for (t in 1:7) {
  label <- levels(officer_stops$tercile_label)[t]
  cat("\n--- Running models for tercile:", label, "---\n")

  panel_t <- panel %>% filter(tercile == t)
  cat("  Officers:", n_distinct(panel_t$officer), " Rows:", nrow(panel_t), "\n")

  results_list[[label]] <- run_core_models(panel_t, prefix = paste0(label, "_"))
}

results_all <- bind_rows(results_list, .id = "tercile")

# save out
saveRDS(results_all, "results/heterogeneity_officer_stops.rds")

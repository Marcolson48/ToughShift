# runs all robustness check models except lagged CFS models

library(dplyr)
library(lubridate)
library(tidyr)
library(arrow)
library(fixest)
library(stringr)
library(purrr)
library(tibble)

set.seed(123)

# workload settings
Sys.setenv(OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")
fixest::setFixest_nthreads(1)

# create output directory if it doesn't exist
dir.create("results", recursive = TRUE, showWarnings = FALSE)

# Load data
stops <- read_parquet("results/stops_cfs.parquet")

# create flags for stops that confidently determine shift
flags <- stops %>%
  group_by(officer, date) %>%
  summarise(
    any_7_12   = any(hour >= 7  & hour <= 12),
    any_17_19  = any(hour >= 16 & hour <= 19),
    any_1_4    = any(hour >= 1  & hour <= 4),
    any_5_6    = any(hour %in% c(5L, 6L)),
    any_13_16  = any(hour >= 13 & hour <= 16),
    any_20_23  = any(hour >= 20 & hour <= 23),
    any_0      = any(hour == 0L),
    any_5      = any(hour == 5L),
    any_13     = any(hour == 13L),
    any_20     = any(hour == 20L),
    .groups = "drop_last"
  ) %>%
  arrange(officer, date) %>%
  mutate(
    any_5_6_tomorrow    = lead(any_5_6, default = FALSE),
    any_20_23_yesterday = lag(any_20_23, default = FALSE),
    any_0_tomorrow      = lead(any_0, default = FALSE)
  ) %>%
  ungroup()

stops <- stops %>% left_join(flags, by = c("officer", "date"))

# assign shift based on flags (confident assignments only)
stops <- stops %>%
  mutate(shift = NA_integer_) %>%
  mutate(shift = if_else(any_7_12, 1L, shift)) %>%
  mutate(shift = if_else(is.na(shift) & any_17_19, 2L, shift)) %>%
  mutate(shift = if_else(is.na(shift) & any_1_4, 3L, shift)) %>%
  mutate(
    shift = case_when(
      is.na(shift) & any_5_6 & any_13_16 ~ 1L,
      is.na(shift) & any_13_16 & (any_20_23 | any_0_tomorrow) ~ 2L,
      is.na(shift) & (any_20_23 | any_0_tomorrow) & any_5_6_tomorrow ~ 3L,
      is.na(shift) & (any_20_23_yesterday | any_0) & any_5_6 ~ 3L,
      TRUE ~ shift
    )
  )

# mark which observations have confident vs ambiguous shift assignments
stops <- stops %>%
  mutate(shift_confident = !is.na(shift))

# Keep columns needed downstream
df_base <- stops %>%
  select(officer, district, dow, month, year, date, hour, shift, shift_confident,
         any_5, any_13, any_20, any_5_6, any_13_16, any_20_23, any_0,
         any_5_6_tomorrow, any_20_23_yesterday, any_0_tomorrow,
         crim_vio, civil_vio, subj_sex, subj_race, subj_age)

rm(stops, flags); invisible(gc())

# load calls for service data
calls <- read_parquet("results/cleaned_cfs.parquet") %>%
  mutate(
    date = as_date(date),
    date = if_else(hour == 24, date + days(1), date),
    hour = if_else(hour == 24, 0L, as.integer(hour))
  )

# helper to add derived columns missing from pre-built parquet files
finish_panel <- function(df) {
  df %>%
    mutate(
      total         = replace_na(total, 0),
      civ_per_stop  = total_civil_vio / ifelse(num_stops == 0, NA_real_, num_stops),
      crim_per_stop = total_crim_vio  / ifelse(num_stops == 0, NA_real_, num_stops),
      fe_dwh = interaction(district, dow, hour, drop = TRUE),
      fe_dm  = interaction(district, year, month, drop = TRUE),
      fe_dws = interaction(district, shift, dow, drop = TRUE),
      fe_dw  = interaction(district, dow, drop = TRUE)
    )
}

# safe feols wrapper
safe_feols <- function(formula, data, ...) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0L) return(NULL)
  tryCatch(fixest::feols(formula, data = data, lean = TRUE, ...),
           error = function(e) NULL)
}

# extract coefficients and SEs
pull_terms <- function(mod, wanted) {
  if (is.null(mod)) return(tibble(term = character(), estimate = numeric(), se = numeric(), pval = numeric()))
  cf <- stats::coef(mod)
  se <- tryCatch(fixest::se(mod), error = function(e) rep(NA_real_, length(cf)))
  pv <- tryCatch(fixest::pvalue(mod), error = function(e) rep(NA_real_, length(cf)))
  keep <- names(cf) %in% wanted
  if (!any(keep)) return(tibble(term = character(), estimate = numeric(), se = numeric(), pval = numeric()))
  tibble(term = names(cf)[keep], estimate = unname(cf[keep]), se = unname(se[keep]), pval = unname(pv[keep]))
}

# extract goodness-of-fit stats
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

# build panel dataset from stop-level data
build_panel <- function(df, calls) {
  # create shift start times based on shift and early/late
  df <- df %>%
    mutate(
      shift_start = case_when(
        shift == 1 & early_late == "early" ~ ymd_hms(paste(date, "05:00:00")),
        shift == 1 & early_late == "late" ~ ymd_hms(paste(date, "06:00:00")),
        shift == 2 & hour < 11 & early_late == "early" ~ ymd_hms(paste(date - days(1), "13:00:00")),
        shift == 2 & hour < 11 & early_late == "late" ~ ymd_hms(paste(date - days(1), "14:00:00")),
        shift == 2 & hour > 11 & early_late == "early" ~ ymd_hms(paste(date, "13:00:00")),
        shift == 2 & hour > 11 & early_late == "late" ~ ymd_hms(paste(date, "14:00:00")),
        shift == 3 & hour < 9 & early_late == "early" ~ ymd_hms(paste(date - days(1), "20:00:00")),
        shift == 3 & hour < 9 & early_late == "late" ~ ymd_hms(paste(date - days(1), "21:00:00")),
        shift == 3 & hour > 17 & early_late == "early" ~ ymd_hms(paste(date, "20:00:00")),
        shift == 3 & hour > 17 & early_late == "late" ~ ymd_hms(paste(date, "21:00:00")),
        TRUE ~ NA_POSIXct_
      )
    )

  # create hour into shift
  df <- df %>%
    mutate(
      hour_into_shift = case_when(
        shift == 1 & early_late == "early" ~ hour - 4,
        shift == 2 & early_late == "early" & hour > 12 ~ hour - 12,
        shift == 2 & early_late == "early" & hour < 12 ~ hour + 12,
        shift == 3 & early_late == "early" & hour > 17 ~ hour - 19,
        shift == 3 & early_late == "early" & hour < 10 ~ hour + 5,
        shift == 1 & early_late == "late" ~ hour - 5,
        shift == 2 & early_late == "late" & hour > 12 ~ hour - 13,
        shift == 2 & early_late == "late" & hour < 12 ~ hour + 11,
        shift == 3 & early_late == "late" & hour > 17 ~ hour - 20,
        shift == 3 & early_late == "late" & hour < 10 ~ hour + 4
      )
    )

  # filter to shift hours of interest
  df <- df %>%
    filter(hour_into_shift > 0 & hour_into_shift < 11) %>%
    mutate(shift_date = as.Date(shift_start))

  # aggregate by shift hour
  agg <- df %>%
    group_by(officer, shift_date, shift_start, shift, district, date, dow, month, year,
             hour_into_shift, hour) %>%
    summarise(
      num_stops = n(),
      total_crim_vio = sum(crim_vio, na.rm = TRUE),
      total_civil_vio = sum(civil_vio, na.rm = TRUE),
      .groups = "drop"
    )

  # create complete grid
  shifts <- df %>%
    distinct(officer, shift_date, shift_start, shift, district, date, dow, month, year)

  complete_shifts <- shifts %>%
    crossing(tibble(hour_into_shift = 1:10)) %>%
    mutate(
      hour = shift_start + hours(hour_into_shift - 1),
      date = as_date(hour),
      hour = hour(hour)
    )

  # join and fill zeros for num_stops only;
  # violation columns stay NA for zero-stop hours
  key_cols <- c("officer", "shift_date", "shift_start", "shift", "district",
                "date", "dow", "month", "year", "hour_into_shift", "hour")

  final <- full_join(complete_shifts, agg, by = key_cols) %>%
    mutate(num_stops = ifelse(is.na(num_stops), 0, num_stops)) %>%
    arrange(officer, shift_date, hour_into_shift)

  # merge CFS
  final <- final %>%
    left_join(calls, by = c("date", "hour")) %>%
    mutate(
      total = replace_na(total, 0),
      civ_per_stop = total_civil_vio / ifelse(num_stops == 0, NA_real_, num_stops),
      crim_per_stop = total_crim_vio / ifelse(num_stops == 0, NA_real_, num_stops)
    )

  # create fixed effects
  final <- final %>%
    mutate(
      fe_dwh = interaction(district, dow, hour, drop = TRUE),
      fe_dm = interaction(district, year, month, drop = TRUE),
      fe_dws = interaction(district, shift, dow, drop = TRUE),
      fe_dw = interaction(district, dow, drop = TRUE)
    )

  return(final)
}

# run all 15 core models and extract results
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

  treat <- safe_feols(num_stops ~ end_shift + total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap, cluster = "officer")

  treat2 <- safe_feols(num_stops ~ end_shift + total |
                         officer + fe_dwh + fe_dm + fe_dws,
                       data = df_overlap2, cluster = "officer")

  # civil violations models
  civ2 <- safe_feols(civ_per_stop ~ end_shift + total |
                       officer + fe_dwh + fe_dm + fe_dws,
                     data = df_overlap, cluster = "officer")

  civ3 <- safe_feols(civ_per_stop ~ end_shift + total |
                       officer + fe_dwh + fe_dm + fe_dws,
                     data = df_overlap2, cluster = "officer")

  # criminal violations models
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
    pull_gof(treat, paste0(prefix, "treat")),
    pull_gof(treat2, paste0(prefix, "treat2")),
    pull_gof(civ2, paste0(prefix, "civ2")),
    pull_gof(civ3, paste0(prefix, "civ3")),
    pull_gof(crim2, paste0(prefix, "crim2")),
    pull_gof(crim3, paste0(prefix, "crim3"))
  )

  res <- bind_rows(
    pull_terms(neg_total, c(hrs, "total")) %>% mutate(model = paste0(prefix, "neg_total"), param = term),
    pull_terms(treat, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "treat"), param = term),
    pull_terms(treat2, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "treat2"), param = term),

    pull_terms(civ2, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "civ2"), param = term),
    pull_terms(civ3, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "civ3"), param = term),

    pull_terms(crim2, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "crim2"), param = term),
    pull_terms(crim3, c("end_shift", "total")) %>% mutate(model = paste0(prefix, "crim3"), param = term)
  ) %>%
    select(model, param, estimate, se, pval)

  bind_rows(res, gof_res)
}


# LISTWISE DELETION 
panel_listwise <- read_parquet("results/listwise_delete.parquet") %>% finish_panel()
results_listwise <- run_core_models(panel_listwise, prefix = "ld_")

# save
saveRDS(results_listwise, "results/robustness_listwise_deletion.rds")

rm(panel_listwise); gc()


# WORST-CASE BOUNDS
results_bounds <- list()

# we already have early and late panel data
panel_late <- read_parquet("results/late_bound.parquet") %>% finish_panel()
results_bounds$late <- run_core_models(panel_late, prefix = "wc_late_")
rm(panel_late); gc()

panel_early <- read_parquet("results/early_bound.parquet") %>% finish_panel()
results_bounds$early <- run_core_models(panel_early, prefix = "wc_early_")
rm(panel_early); gc()

# combine and save
results_bounds_all <- bind_rows(results_bounds)
saveRDS(results_bounds_all, "results/robustness_worst_case_bounds.rds")

rm(results_bounds, results_bounds_all); gc()


# ROLLING SHIFT INFERENCE
# function to infer shift from lookback window
# expands window up to max_lookback when no evidence found; ties broken randomly
infer_shift_rolling <- function(df_base, lookback_days, max_lookback = 35) {
  cat("Processing", lookback_days, "day lookback (expanding up to", max_lookback, "days)...\n")

  # get confident shift assignments for lookback reference
  confident_shifts <- df_base %>%
    filter(shift_confident == TRUE) %>%
    select(officer, date, shift) %>%
    distinct()

  # all unique officer-dates
  officer_dates <- df_base %>%
    distinct(officer, date) %>%
    arrange(officer, date)

  # helper: compute shift counts for given officer-dates and window size
  compute_shift_counts <- function(od, window) {
    od %>%
      mutate(
        lookback_start = date - days(window),
        lookback_end = date - days(1)
      ) %>%
      left_join(
        confident_shifts %>% rename(lookback_date = date, lookback_shift = shift),
        by = "officer",
        relationship = "many-to-many"
      ) %>%
      filter(lookback_date >= lookback_start & lookback_date <= lookback_end) %>%
      group_by(officer, date) %>%
      summarise(
        shift_1_count = sum(lookback_shift == 1L, na.rm = TRUE),
        shift_2_count = sum(lookback_shift == 2L, na.rm = TRUE),
        shift_3_count = sum(lookback_shift == 3L, na.rm = TRUE),
        total_lookback = n(),
        .groups = "drop"
      )
  }

  # helper: resolve shift from counts with random tie-breaking
  resolve_shifts <- function(counts) {
    counts %>%
      rowwise() %>%
      mutate(
        max_count = max(shift_1_count, shift_2_count, shift_3_count),
        inferred_shift = {
          tied <- c(1L, 2L, 3L)[c(shift_1_count, shift_2_count, shift_3_count) == max_count]
          if (length(tied) == 1L) tied else sample(tied, 1L)
        }
      ) %>%
      ungroup() %>%
      select(officer, date, inferred_shift)
  }

  # initial pass with specified lookback
  initial_counts <- compute_shift_counts(officer_dates, lookback_days)
  resolved <- resolve_shifts(initial_counts)

  # unresolved = officer-dates with zero evidence in the initial window
  unresolved <- officer_dates %>%
    anti_join(resolved, by = c("officer", "date"))

  cat("  Initial window:", nrow(resolved), "resolved,", nrow(unresolved), "unresolved\n")

  # iteratively expand window for unresolved cases until evidence or max_lookback
  if (nrow(unresolved) > 0 && lookback_days < max_lookback) {
    for (window in (lookback_days + 1):max_lookback) {
      if (nrow(unresolved) == 0) break

      new_counts <- compute_shift_counts(unresolved, window)
      if (nrow(new_counts) > 0) {
        new_resolved <- resolve_shifts(new_counts)
        resolved <- bind_rows(resolved, new_resolved)
        unresolved <- unresolved %>%
          anti_join(new_resolved, by = c("officer", "date"))
      }
    }
    cat("  After expansion to", max_lookback, "days:", nrow(resolved), "resolved,",
        nrow(unresolved), "still unresolved\n")
  }

  # apply inferred shift to base data
  df_inferred <- df_base %>%
    left_join(resolved, by = c("officer", "date")) %>%
    filter(!is.na(inferred_shift)) %>%
    mutate(shift = inferred_shift) %>%
    mutate(
      early_late = case_when(
        shift == 1 & any_5 ~ "early",
        shift == 2 & any_13 ~ "early",
        shift == 3 & any_20 ~ "early",
        TRUE ~ NA_character_
      ),
      early_late = ifelse(is.na(early_late),
                          ifelse(runif(n()) < 0.5, "early", "late"),
                          early_late)
    ) %>%
    select(-starts_with("any"), -shift_confident, -inferred_shift)

  cat("  Observations with inferred shift:", nrow(df_inferred), "\n")

  return(df_inferred)
}

# 7-day lookback
df_7day <- infer_shift_rolling(df_base, 7)
panel_7day <- build_panel(df_7day, calls)
results_7day <- run_core_models(panel_7day, prefix = "roll7_")
saveRDS(results_7day, "results/robustness_rolling_7day.rds")
rm(df_7day, panel_7day, results_7day); gc()

# 14-day lookback
df_14day <- infer_shift_rolling(df_base, 14)
panel_14day <- build_panel(df_14day, calls)
results_14day <- run_core_models(panel_14day, prefix = "roll14_")
saveRDS(results_14day, "results/robustness_rolling_14day.rds")
rm(df_14day, panel_14day, results_14day); gc()


# OFFICER ACTIVITY SUMMARY TABLE
officer_summary <- df_base %>%
  group_by(officer) %>%
  summarise(
    total_stops = n(),
    total_days = n_distinct(date),
    first_stop = min(date),
    last_stop = max(date),

    # stops by shift (for confident assignments)
    stops_shift_1 = sum(shift == 1L & shift_confident, na.rm = TRUE),
    stops_shift_2 = sum(shift == 2L & shift_confident, na.rm = TRUE),
    stops_shift_3 = sum(shift == 3L & shift_confident, na.rm = TRUE),
    stops_ambiguous = sum(!shift_confident | is.na(shift)),

    # districts
    n_districts = n_distinct(district),
    primary_district = names(sort(table(district), decreasing = TRUE))[1],

    .groups = "drop"
  ) %>%
  arrange(desc(total_stops))

# summary statistics
cat("Total officers:", nrow(officer_summary), "\n")
cat("Mean stops per officer:", round(mean(officer_summary$total_stops), 1), "\n")
cat("SD stops per officer:", round(sd(officer_summary$total_stops), 1), "\n")
cat("Officers with >1000 stops:", sum(officer_summary$total_stops > 1000), "\n")

saveRDS(officer_summary, "results/officer_activity_summary.rds")

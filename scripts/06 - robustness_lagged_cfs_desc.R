# Replicate main analysis but add lagged CFS control

library(dplyr)
library(lubridate)
library(tidyr)
library(arrow)
library(fixest)
library(stringr)
library(purrr)
library(tibble)
library(future.apply)

set.seed(123)

# workload settings
Sys.setenv(OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")
fixest::setFixest_nthreads(1)

# create output directory if it doesn't exist
dir.create("results", recursive = TRUE, showWarnings = FALSE)

available_cores <- parallel::detectCores()
workers <- max(1, min(10, parallel::detectCores() - 1))
cat("Available cores:", available_cores, "\n")
cat("Using workers:", workers, "\n")
future::plan(multisession, workers = workers)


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

# assign shift based on flags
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

# Keep columns needed downstream
df_base <- stops %>%
  select(officer, district, dow, month, year, date, hour, shift,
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



# create lag_total: CFS from the prior hour
calls_lagged <- calls %>%
  arrange(date, hour) %>%
  mutate(
    # create a datetime for proper lagging across midnight
    datetime = ymd_hms(paste(date, sprintf("%02d:00:00", hour))),
    lag_datetime = datetime - hours(1),
    lag_date = as_date(lag_datetime),
    lag_hour = hour(lag_datetime)
  ) %>%
  select(date, hour, total)

# self-join to get prior hour's total
calls_with_lag <- calls_lagged %>%
  rename(current_date = date, current_hour = hour, current_total = total) %>%
  mutate(
    lag_datetime = ymd_hms(paste(current_date, sprintf("%02d:00:00", current_hour))) - hours(1),
    lag_date = as_date(lag_datetime),
    lag_hour = hour(lag_datetime)
  ) %>%
  left_join(
    calls_lagged %>% rename(lag_date = date, lag_hour = hour, lag_total = total),
    by = c("lag_date", "lag_hour")
  ) %>%
  select(date = current_date, hour = current_hour, total = current_total, lag_total) %>%
  mutate(lag_total = replace_na(lag_total, 0))

# replace calls with lagged version
calls <- calls_with_lag
rm(calls_lagged, calls_with_lag); gc()


# GOF stats pull function
pull_gof <- function(mod, model_name, iter) {
  if (is.null(mod)) {
    return(tibble(model = character(), param = character(),
                  estimate = numeric(), se = numeric(), iter = integer()))
  }
  N <- tryCatch(stats::nobs(mod), error = function(e) NA_real_)
  AdjR2 <- tryCatch(fixest::r2(mod, type = "ar2"), error = function(e) NA_real_)
  Wr2 <- tryCatch(fixest::r2(mod, type = "wr2"), error = function(e) NA_real_)

  tibble(
    model = model_name,
    param = c("N", "Adj.R2", "Within.R2"),
    estimate = c(N, AdjR2, Wr2),
    se = NA_real_,
    iter = iter
  )
}

# Function 1: Hourly models with lagged CFS
run_once_lagged <- function(b, base_seed, df_base, calls) {
  set.seed(base_seed + b)

  # --- RANDOMIZE ambiguous shift and start times -------------------------------
  df <- df_base %>%
    dplyr::mutate(
      early_late = dplyr::case_when(
        shift == 1 & any_5  ~ "early",
        shift == 2 & any_13 ~ "early",
        shift == 3 & any_20 ~ "early",
        TRUE ~ NA_character_
      ),
      .rand  = runif(dplyr::n()),
      .rand2 = runif(dplyr::n()),
      shift = dplyr::case_when(
        !is.na(shift) ~ shift,
        is.na(shift) & any_5_6 & !any_13_16 & !any_20_23 & !any_0 ~ ifelse(.rand < 0.5, 1L, 3L),
        is.na(shift) & any_13_16 & !any_5_6 & !any_20_23 & !any_0 ~ ifelse(.rand < 0.5, 1L, 2L),
        is.na(shift) & (any_20_23 | any_0_tomorrow) & !any_5_6 & !any_13_16 ~ ifelse(.rand < 0.5, 2L, 3L),
        is.na(shift) & (any_20_23_yesterday | any_0) & !any_5_6 & !any_13_16 ~ ifelse(.rand < 0.5, 2L, 3L),
        TRUE ~ NA_integer_
      ),
      early_late = ifelse(is.na(early_late), ifelse(.rand2 < 0.5, "early", "late"), early_late)
    ) %>%
    dplyr::select(-.rand, -.rand2) %>%
    dplyr::filter(!is.na(shift))

  # --- create shift_start + hour_into_shift
  stop_rand <- df %>%
    dplyr::mutate(
      base_dt = lubridate::as_datetime(date),

      start_hour = dplyr::case_when(
        shift == 1 & early_late == "early" ~ 5L,
        shift == 1 & early_late == "late"  ~ 6L,

        shift == 2 & hour < 12 & early_late == "early" ~ -11L,
        shift == 2 & hour < 12 & early_late == "late"  ~ -10L,
        shift == 2 & hour >= 12 & early_late == "early" ~ 13L,
        shift == 2 & hour >= 12 & early_late == "late"  ~ 14L,

        shift == 3 & hour < 10 & early_late == "early" ~ -4L,
        shift == 3 & hour < 10 & early_late == "late"  ~ -3L,
        shift == 3 & hour >= 18 & early_late == "early" ~ 20L,
        shift == 3 & hour >= 18 & early_late == "late"  ~ 21L,
        TRUE ~ NA_integer_
      ),

      shift_start = base_dt + lubridate::hours(start_hour),

      hour_into_shift = dplyr::case_when(
        shift == 1 & early_late == "early" ~ hour - 4L,
        shift == 1 & early_late == "late"  ~ hour - 5L,

        shift == 2 & early_late == "early" & hour >= 12L ~ hour - 12L,
        shift == 2 & early_late == "early" & hour <  12L ~ hour + 12L,
        shift == 2 & early_late == "late"  & hour >= 12L ~ hour - 13L,
        shift == 2 & early_late == "late"  & hour <  12L ~ hour + 11L,

        shift == 3 & early_late == "early" & hour >= 18L ~ hour - 19L,
        shift == 3 & early_late == "early" & hour <  10L ~ hour + 5L,
        shift == 3 & early_late == "late"  & hour >= 18L ~ hour - 20L,
        shift == 3 & early_late == "late"  & hour <  10L ~ hour + 4L,
        TRUE ~ NA_real_
      )
    ) %>%
    dplyr::filter(hour_into_shift > 0 & hour_into_shift < 11) %>%
    dplyr::mutate(shift_date = as.Date(shift_start)) %>%
    dplyr::select(-base_dt, -start_hour)

  # --- BUILD panel dataset
  shifts <- stop_rand %>%
    dplyr::distinct(officer, shift_date, shift_start, shift, district, dow, month, year)

  complete_shifts <- tidyr::crossing(shifts, tibble::tibble(hour_into_shift = 1:10)) %>%
    dplyr::mutate(
      hour_ts = shift_start + lubridate::hours(hour_into_shift - 1L),
      date    = as.Date(hour_ts),
      hour    = lubridate::hour(hour_ts)
    ) %>%
    dplyr::select(-hour_ts)

  agg <- stop_rand %>%
    dplyr::group_by(officer, shift_date, shift_start, shift, district, dow, month, year, hour_into_shift, hour) %>%
    dplyr::summarise(
      num_stops       = dplyr::n(),
      total_civil_vio = sum(civil_vio, na.rm = TRUE),
      total_crim_vio  = sum(crim_vio,  na.rm = TRUE),
      .groups = "drop"
    )

  df_full <- complete_shifts %>%
    dplyr::left_join(agg, by = c("officer", "shift_date", "shift_start", "shift", "district",
                                 "dow", "month", "year", "hour_into_shift", "hour")) %>%
    dplyr::mutate(
      num_stops       = ifelse(is.na(num_stops), 0L, num_stops),
      total_civil_vio = ifelse(is.na(total_civil_vio), 0, total_civil_vio),
      total_crim_vio  = ifelse(is.na(total_crim_vio),  0, total_crim_vio)
    )

  # merge in CFS data with lag_total
  df <- df_full %>%
    dplyr::left_join(calls, by = c("date", "hour")) %>%
    dplyr::mutate(
      total          = tidyr::replace_na(total, 0),
      lag_total      = tidyr::replace_na(lag_total, 0),
      civ_per_stop   = total_civil_vio / ifelse(num_stops == 0, NA_real_, num_stops),
      crim_per_stop  = total_crim_vio  / ifelse(num_stops == 0, NA_real_, num_stops)
    )

  # create fixed effects
  df <- df %>%
    dplyr::mutate(
      fe_dwh = interaction(district, dow, hour, drop = TRUE),
      fe_dm  = interaction(district, year, month, drop = TRUE),
      fe_dws = interaction(district, shift, dow, drop = TRUE),
      fe_dw  = interaction(district, dow, drop = TRUE)
    )

  # create overlap datasets
  df_overlap <- df %>%
    dplyr::filter(hour %in% c(5L, 6L, 14L, 15L, 22L, 23L)) %>%
    dplyr::mutate(
      end_shift = as.integer(
        (shift == 1 & hour %in% c(14L, 15L)) |
          (shift == 2 & hour %in% c(22L, 23L)) |
          (shift == 3 & hour %in% c(5L, 6L))
      ),
      early_end = as.integer((shift == 1 & hour == 14L) | (shift == 2 & hour == 22L) | (shift == 3 & hour == 5L)),
      late_end  = as.integer((shift == 1 & hour == 15L) | (shift == 2 & hour == 23L) | (shift == 3 & hour == 6L))
    )

  df_overlap2 <- df_overlap %>%
    dplyr::group_by(officer) %>%
    dplyr::filter(dplyr::n_distinct(shift) > 1L) %>%
    dplyr::ungroup()

  df_early <- df %>%
    dplyr::filter(
      !(shift == 1 & hour > 14L),
      !(shift == 2 & (hour > 22L | hour < 2L)),
      !(shift == 3 & hour > 5L  & hour < 10L)
    ) %>%
    dplyr::mutate(early_end = as.integer((shift == 1 & hour == 14L) | (shift == 2 & hour == 22L) | (shift == 3 & hour == 5L)))

  df_late <- df %>%
    dplyr::filter(
      !(shift == 1 & hour > 15L),
      !(shift == 2 & (hour > 23L | hour < 2L)),
      !(shift == 3 & hour > 6L  & hour < 11L)
    ) %>%
    dplyr::mutate(late_end = as.integer((shift == 1 & hour == 15L) | (shift == 2 & hour == 23L) | (shift == 3 & hour == 6L)))

  # --- safe feols wrapper
  safe_feols <- function(formula, data, ...) {
    if (is.null(data) || !is.data.frame(data) || nrow(data) == 0L) return(NULL)
    tryCatch(fixest::feols(formula, data = data, lean = TRUE, ...),
             error = function(e) NULL)
  }

  # pull terms function
  pull_terms <- function(mod, wanted) {
    if (is.null(mod)) return(tibble::tibble(term = character(), estimate = numeric(), se = numeric(), pval = numeric()))
    cf <- stats::coef(mod)
    se <- tryCatch(fixest::se(mod), error = function(e) rep(NA_real_, length(cf)))
    pv <- tryCatch(fixest::pvalue(mod), error = function(e) rep(NA_real_, length(cf)))
    keep <- names(cf) %in% wanted
    if (!any(keep)) return(tibble::tibble(term = character(), estimate = numeric(), se = numeric(), pval = numeric()))
    tibble::tibble(term = names(cf)[keep], estimate = unname(cf[keep]), se = unname(se[keep]), pval = unname(pv[keep]))
  }

  # --- ANALYSIS with lagged CFS ---
  # traffic stop models (now with lag_total)
  neg_total <- safe_feols(num_stops ~ i(hour_into_shift, ref = 5) + total + lag_total |
                            officer + fe_dwh + fe_dm + fe_dws,
                          data = df, cluster = "officer")

  # single_early <- safe_feols(num_stops ~ early_end + total + lag_total |
  #                              officer + fe_dw + fe_dm + fe_dws,
  #                            data = df_early, cluster = "officer")

  # single_late <- safe_feols(num_stops ~ late_end + total + lag_total |
  #                             officer + fe_dw + fe_dm + fe_dws,
  #                           data = df_late, cluster = "officer")

  treat <- safe_feols(num_stops ~ end_shift + total + lag_total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap, cluster = "officer")

  treat2 <- safe_feols(num_stops ~ end_shift + total + lag_total |
                         officer + fe_dwh + fe_dm + fe_dws,
                       data = df_overlap2, cluster = "officer")

  # civil violations models
  # civ_total <- safe_feols(civ_per_stop ~ i(hour_into_shift, ref = 5) + total + lag_total |
  #                           officer + fe_dwh + fe_dm + fe_dws,
  #                         data = df, cluster = "officer")

  # civ_early <- safe_feols(civ_per_stop ~ early_end + total + lag_total |
  #                           officer + fe_dw + fe_dm + fe_dws,
  #                         data = df_early, cluster = "officer")

  # civ_late <- safe_feols(civ_per_stop ~ late_end + total + lag_total |
  #                          officer + fe_dw + fe_dm + fe_dws,
  #                        data = df_late, cluster = "officer")

  civ2 <- safe_feols(civ_per_stop ~ end_shift + total + lag_total |
                       officer + fe_dwh + fe_dm + fe_dws,
                     data = df_overlap, cluster = "officer")

  civ3 <- safe_feols(civ_per_stop ~ end_shift + total + lag_total |
                       officer + fe_dwh + fe_dm + fe_dws,
                     data = df_overlap2, cluster = "officer")

  # criminal violations models
  # crim_total <- safe_feols(crim_per_stop ~ i(hour_into_shift, ref = 5) + total + lag_total |
  #                            officer + fe_dwh + fe_dm + fe_dws,
  #                          data = df, cluster = "officer")

  # crim_early <- safe_feols(crim_per_stop ~ early_end + total + lag_total |
  #                            officer + fe_dw + fe_dm + fe_dws,
  #                          data = df_early, cluster = "officer")

  # crim_late <- safe_feols(crim_per_stop ~ late_end + total + lag_total |
  #                           officer + fe_dw + fe_dm + fe_dws,
  #                         data = df_late, cluster = "officer")

  crim2 <- safe_feols(crim_per_stop ~ end_shift + total + lag_total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap, cluster = "officer")

  crim3 <- safe_feols(crim_per_stop ~ end_shift + total + lag_total |
                        officer + fe_dwh + fe_dm + fe_dws,
                      data = df_overlap2, cluster = "officer")

  # --- EXTRACT terms of interest (now including lag_total)
  gof_res <- dplyr::bind_rows(
    pull_gof(neg_total, "neg_total", b),
    pull_gof(treat, "treat", b),
    pull_gof(treat2, "treat2", b),
    pull_gof(civ2, "civ2", b),
    pull_gof(civ3, "civ3", b),
    pull_gof(crim2, "crim2", b),
    pull_gof(crim3, "crim3", b)
  )

  hrs <- paste0("hour_into_shift::", setdiff(sort(unique(df$hour_into_shift)), 5))

  res <- dplyr::bind_rows(
    pull_terms(neg_total, c(hrs, "total", "lag_total")) %>% dplyr::mutate(model = "neg_total", param = term),
    pull_terms(treat, c("end_shift", "total", "lag_total")) %>% dplyr::mutate(model = "treat", param = term),
    pull_terms(treat2, c("end_shift", "total", "lag_total")) %>% dplyr::mutate(model = "treat2", param = term),

    pull_terms(civ2, c("end_shift", "total", "lag_total")) %>% dplyr::mutate(model = "civ2", param = term),
    pull_terms(civ3, c("end_shift", "total", "lag_total")) %>% dplyr::mutate(model = "civ3", param = term),

    pull_terms(crim2, c("end_shift", "total", "lag_total")) %>% dplyr::mutate(model = "crim2", param = term),
    pull_terms(crim3, c("end_shift", "total", "lag_total")) %>% dplyr::mutate(model = "crim3", param = term)
  ) %>%
    dplyr::select(model, param, estimate, se, pval) %>%
    dplyr::mutate(iter = b)

  dplyr::bind_rows(res, gof_res)
}


# run
B <- 1000  # number of iterations
base_seed <- 123


# Run hourly models
draws <- future_lapply(
  seq_len(B),
  run_once_lagged,
  base_seed = base_seed,
  df_base = df_base,
  calls = calls,
  future.seed = TRUE
)

iter <- bind_rows(draws)
final <- iter
saveRDS(final, "results/robustness_lagged_all_iters.rds")

# Pool results
final_summary <- final %>%
  group_by(model, param) %>%
  summarise(
    # number of iterations that were not NA
    M = sum(!is.na(estimate) & !is.na(se)),

    # simple mean of each estimate
    mean = mean(estimate, na.rm = TRUE),

    # Rubin (1976) computations for SEs
    W = mean(se^2, na.rm = TRUE),  # within-iteration variance
    B = var(estimate, na.rm = TRUE),  # between-iteration variance
    T_var = W + (1 + 1/M) * B,  # total variance
    se_total = sqrt(T_var),
    nu = ifelse(M > 1 & B > 0, (M - 1) * (1 + W / ((1 + 1/M) * B))^2, Inf),

    # 95% CI
    ci_low = mean - qt(0.975, df = nu) * se_total,
    ci_high = mean + qt(0.975, df = nu) * se_total,

    # percentile stats
    minimum = min(estimate, na.rm = TRUE),
    p025 = quantile(estimate, 0.025, na.rm = TRUE),
    p050 = quantile(estimate, 0.050, na.rm = TRUE),
    p100 = quantile(estimate, 0.100, na.rm = TRUE),
    p900 = quantile(estimate, 0.900, na.rm = TRUE),
    p950 = quantile(estimate, 0.950, na.rm = TRUE),
    p975 = quantile(estimate, 0.975, na.rm = TRUE),
    maximum = max(estimate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  select(model, param, mean, se_total, minimum, maximum)

# calculate p-values
final_summary <- final_summary %>%
  mutate(pval = 2 * (1 - pnorm(abs(mean / se_total))))

# round to five decimals
final_summary <- final_summary %>%
  mutate(across(where(is.numeric), ~ round(., 5)))

# save
saveRDS(final_summary, "results/robustness_lagged_final_summary.rds")

# reset parallel plan
future::plan(sequential)

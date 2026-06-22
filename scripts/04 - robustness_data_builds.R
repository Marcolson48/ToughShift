# Build the following datasets for robustness checks:
#
#   results/early_bound.parquet     - every ambiguous stop assigned to the shift in which it falls EARLY  (lower bound on the end-of-shift effect)
#
#   results/late_bound.parquet      - every ambiguous stop assigned to the shift in which it falls LATE   (upper bound)
#
#   results/listwise_delete.parquet - every ambiguous stop dropped (confident shift assignments only)


library(dplyr)
library(lubridate)
library(tidyr)
library(arrow)
library(tibble)

set.seed(15)
Sys.setenv(OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")

output_dir <- "results"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# INITIAL SHIFT ASSIGNMENT PROCEDURE (identical to main analysis) ------------
stops <- read_parquet("results/stops_cfs.parquet")

# switch hour == 24 to hour 0 on the following day for ease of interpretation
stops <- stops %>%
  mutate(
    date = as_date(date),
    date = if_else(hour == 24, date + days(1), date),
    hour = if_else(hour == 24, 0L, as.integer(hour))
  )

# create flags for stops that confidently determine shift
flags <- stops %>%
  group_by(officer, date) %>%
  summarise(
    any_7_12   = any(hour >= 7  & hour <= 12),
    any_17_19  = any(hour >= 16 & hour <= 19),
    any_1_4    = any(hour >= 1  & hour <= 4),
    any_5_6    = any(hour %in% c(5L,6L)),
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
    any_0_tomorrow      = lead(any_0,   default = FALSE)
  ) %>%
  ungroup()

stops <- stops %>% left_join(flags, by = c("officer","date"))

# assign shift based on flags (the confident assignments)
stops <- stops %>%
  mutate(shift = NA_integer_) %>%
  mutate(shift = if_else(any_7_12, 1L, shift)) %>%
  mutate(shift = if_else(is.na(shift) & any_17_19, 2L, shift)) %>%
  mutate(shift = if_else(is.na(shift) & any_1_4,   3L, shift)) %>%
  mutate(
    shift = case_when(
      is.na(shift) & any_5_6 & any_13_16 ~ 1L,
      is.na(shift) & any_13_16 & (any_20_23 | any_0_tomorrow) ~ 2L,
      is.na(shift) & (any_20_23 | any_0_tomorrow) & any_5_6_tomorrow ~ 3L,
      is.na(shift) & (any_20_23_yesterday | any_0) & any_5_6 ~ 3L,
      TRUE ~ shift
    )
  )

# Keep only columns we need downstream
df_base <- stops %>%
  select(officer, district, dow, month, year, date, hour, shift,
         any_5, any_13, any_20, any_5_6, any_13_16, any_20_23, any_0,
         any_5_6_tomorrow, any_20_23_yesterday, any_0_tomorrow,
         crim_vio, civil_vio, subj_sex, subj_race, subj_age)
rm(stops, flags); invisible(gc())

# calls for service
calls <- read_parquet("results/cleaned_cfs.parquet") %>%
  mutate(date = as_date(date),
         date = if_else(hour == 24, date + days(1), date),
         hour = if_else(hour == 24, 0L, as.integer(hour)))

# ---- HELPERS ----------------------------------------------------------------

# Assign the early/late START. "early" if the officer-day has a stop at the
# canonical early-start hour for its shift; otherwise a seeded coin flip.
assign_early_late <- function(df_stop) {
  df_stop %>%
    mutate(
      early_late = case_when(
        shift == 1 & any_5  ~ "early",
        shift == 2 & any_13 ~ "early",
        shift == 3 & any_20 ~ "early",
        TRUE ~ NA_character_
      ),
      early_late = ifelse(is.na(early_late),
                          ifelse(runif(n()) < 0.5, "early", "late"),
                          early_late)
    ) %>%
    select(-starts_with("any"))
}

# same build function as main analysis
build_panel <- function(df_stop, calls) {
  df_stop <- df_stop %>%
    mutate(
      shift_start = case_when(
        shift == 1 & early_late == "early" ~ ymd_hms(paste(date, "05:00:00")),
        shift == 1 & early_late == "late"  ~ ymd_hms(paste(date, "06:00:00")),
        shift == 2 & hour < 11 & early_late == "early" ~ ymd_hms(paste(date - days(1), "13:00:00")),
        shift == 2 & hour < 11 & early_late == "late"  ~ ymd_hms(paste(date - days(1), "14:00:00")),
        shift == 2 & hour > 11 & early_late == "early" ~ ymd_hms(paste(date, "13:00:00")),
        shift == 2 & hour > 11 & early_late == "late"  ~ ymd_hms(paste(date, "14:00:00")),
        shift == 3 & hour < 9 & early_late == "early" ~ ymd_hms(paste(date - days(1), "20:00:00")),
        shift == 3 & hour < 9 & early_late == "late"  ~ ymd_hms(paste(date - days(1), "21:00:00")),
        shift == 3 & hour > 17 & early_late == "early" ~ ymd_hms(paste(date, "20:00:00")),
        shift == 3 & hour > 17 & early_late == "late"  ~ ymd_hms(paste(date, "21:00:00")),
        TRUE ~ NA_POSIXct_
      ),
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
    ) %>%
    filter(hour_into_shift > 0 & hour_into_shift < 11) %>%
    mutate(shift_date = as.Date(shift_start))

  agg <- df_stop %>%
    group_by(officer, shift_date, shift_start, shift, district, date, dow, month, year,
             hour_into_shift, hour) %>%
    summarise(
      num_stops       = n(),
      total_crim_vio  = sum(crim_vio, na.rm = TRUE),
      total_civil_vio = sum(civil_vio, na.rm = TRUE),
      .groups = "drop"
    )

  shifts <- df_stop %>%
    distinct(officer, shift_date, shift_start, shift, district, date, dow, month, year)

  complete_shifts <- shifts %>%
    crossing(tibble(hour_into_shift = 1:10)) %>%
    mutate(
      hour = shift_start + hours(hour_into_shift - 1),
      date = as_date(hour),
      hour = hour(hour)
    )

  key_cols <- c("officer", "shift_date", "shift_start", "shift", "district",
                "date", "dow", "month", "year", "hour_into_shift", "hour")

  full_join(complete_shifts, agg, by = key_cols) %>%
    mutate(num_stops = ifelse(is.na(num_stops), 0, num_stops)) %>%
    arrange(officer, shift_date, hour_into_shift) %>%
    left_join(calls, by = c("date", "hour"))
}

# ---- BUILD THE THREE BOUND PANELS -------------------------------------------

# LISTWISE DELETION
set.seed(15)
panel_listwise <- df_base %>%
  filter(!is.na(shift)) %>%
  assign_early_late() %>%
  build_panel(calls)
write_parquet(panel_listwise, file.path(output_dir, "listwise_delete.parquet"))
cat("Wrote", file.path(output_dir, "listwise_delete.parquet"),
    "(", nrow(panel_listwise), "rows )\n")

# LATE BOUND
set.seed(15)
panel_late <- df_base %>%
  mutate(shift = case_when(
    !is.na(shift) ~ shift,
    is.na(shift) & any_5_6   & !any_13_16 & !any_20_23 & !any_0          ~ 3L,
    is.na(shift) & any_13_16 & !any_5_6   & !any_20_23 & !any_0          ~ 1L,
    is.na(shift) & (any_20_23 | any_0_tomorrow)  & !any_5_6 & !any_13_16 ~ 2L,
    is.na(shift) & (any_20_23_yesterday | any_0) & !any_5_6 & !any_13_16 ~ 2L,
    TRUE ~ NA_integer_
  )) %>%
  filter(!is.na(shift)) %>%
  assign_early_late() %>%
  build_panel(calls)
write_parquet(panel_late, file.path(output_dir, "late_bound.parquet"))
cat("Wrote", file.path(output_dir, "late_bound.parquet"),
    "(", nrow(panel_late), "rows )\n")

# EARLY BOUND
set.seed(15)
panel_early <- df_base %>%
  mutate(shift = case_when(
    !is.na(shift) ~ shift,
    is.na(shift) & any_5_6   & !any_13_16 & !any_20_23 & !any_0          ~ 1L,
    is.na(shift) & any_13_16 & !any_5_6   & !any_20_23 & !any_0          ~ 2L,
    is.na(shift) & (any_20_23 | any_0_tomorrow)  & !any_5_6 & !any_13_16 ~ 3L,
    is.na(shift) & (any_20_23_yesterday | any_0) & !any_5_6 & !any_13_16 ~ 3L,
    TRUE ~ NA_integer_
  )) %>%
  filter(!is.na(shift)) %>%
  assign_early_late() %>%
  build_panel(calls)
write_parquet(panel_early, file.path(output_dir, "early_bound.parquet"))
cat("Wrote", file.path(output_dir, "early_bound.parquet"),
    "(", nrow(panel_early), "rows )\n")

cat("\nDone. Three bound panels written to ", output_dir, "/\n", sep = "")

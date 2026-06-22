library(dplyr)

# ---------------------------------------------------------------------------
# Denominators: mean of each model's outcome on each model's estimation sample
# ---------------------------------------------------------------------------
build_denominators <- function(desc_path) {

  df <- readRDS(desc_path) %>%
    mutate(
      # per-stop ratios, NA when the officer-hour cell has no stops
      civ_per_stop  = ifelse(num_stops == 0, NA_real_, total_civil_vio / num_stops),
      crim_per_stop = ifelse(num_stops == 0, NA_real_, total_crim_vio  / num_stops)
    )

  # define samples for each model
  S_ALL      <- df
  S_OVERLAP  <- df %>% filter(hour %in% c(5L, 6L, 14L, 15L, 22L, 23L))
  S_OVERLAP2 <- S_OVERLAP %>% group_by(officer) %>%
    filter(n_distinct(shift) > 1L) %>% ungroup()
  S_EARLY    <- df %>% filter(!(shift == 1 & hour > 14L),
                              !(shift == 2 & hour > 22L | hour < 2L),
                              !(shift == 3 & hour > 5L  & hour < 10L))
  S_LATE     <- df %>% filter(!(shift == 1 & hour > 15L),
                              !(shift == 2 & hour > 23L | hour < 2L),
                              !(shift == 3 & hour > 6L  & hour < 11L))
  shift_tot         <- df %>% group_by(officer, shift_start) %>%
    summarise(tot = sum(num_stops), .groups = "drop")
  denom_chunk_stops <- mean(shift_tot$tot,    na.rm = TRUE)
  denom_chunk_civ   <- mean(df$civ_per_stop,  na.rm = TRUE)
  denom_chunk_crim  <- mean(df$crim_per_stop, na.rm = TRUE)

  # helper: mean of `col` on sample `d`, plus the effective (non-NA) N
  dn <- function(d, col) {
    x <- d[[col]]
    tibble(denominator = mean(x, na.rm = TRUE), denom_n = sum(!is.na(x)))
  }

  # --- model -> (outcome, sample) lookup -----------------------------------
  dplyr::bind_rows(
    tibble(model = "neg_total",    outcome = "num_stops")      %>% bind_cols(dn(S_ALL,      "num_stops")),
    tibble(model = "treat",        outcome = "num_stops")      %>% bind_cols(dn(S_OVERLAP,  "num_stops")),
    tibble(model = "treat2",       outcome = "num_stops")      %>% bind_cols(dn(S_OVERLAP2, "num_stops")),
    tibble(model = "single_early", outcome = "num_stops")      %>% bind_cols(dn(S_EARLY,    "num_stops")),
    tibble(model = "single_late",  outcome = "num_stops")      %>% bind_cols(dn(S_LATE,     "num_stops")),
    tibble(model = "chunk",        outcome = "stops_per_officer_shift",
           denominator = denom_chunk_stops, denom_n = nrow(shift_tot)),

    tibble(model = "civ_total",    outcome = "civ_per_stop")   %>% bind_cols(dn(S_ALL,      "civ_per_stop")),
    tibble(model = "civ_early",    outcome = "civ_per_stop")   %>% bind_cols(dn(S_EARLY,    "civ_per_stop")),
    tibble(model = "civ_late",     outcome = "civ_per_stop")   %>% bind_cols(dn(S_LATE,     "civ_per_stop")),
    tibble(model = "civ2",         outcome = "civ_per_stop")   %>% bind_cols(dn(S_OVERLAP,  "civ_per_stop")),
    tibble(model = "civ3",         outcome = "civ_per_stop")   %>% bind_cols(dn(S_OVERLAP2, "civ_per_stop")),
    tibble(model = "civ_chunk",    outcome = "civ_per_stop",
           denominator = denom_chunk_civ, denom_n = sum(!is.na(df$civ_per_stop))),

    tibble(model = "crim_total",   outcome = "crim_per_stop")  %>% bind_cols(dn(S_ALL,      "crim_per_stop")),
    tibble(model = "crim_early",   outcome = "crim_per_stop")  %>% bind_cols(dn(S_EARLY,    "crim_per_stop")),
    tibble(model = "crim_late",    outcome = "crim_per_stop")  %>% bind_cols(dn(S_LATE,     "crim_per_stop")),
    tibble(model = "crim2",        outcome = "crim_per_stop")  %>% bind_cols(dn(S_OVERLAP,  "crim_per_stop")),
    tibble(model = "crim3",        outcome = "crim_per_stop")  %>% bind_cols(dn(S_OVERLAP2, "crim_per_stop")),
    tibble(model = "crim_chunk",   outcome = "crim_per_stop",
           denominator = denom_chunk_crim, denom_n = sum(!is.na(df$crim_per_stop)))
  )
}

# ---------------------------------------------------------------------------
# Attach denominators to the pooled coefficients and compute the % change
# ---------------------------------------------------------------------------
non_coef <- c("total", "N", "Adj.R2", "Within.R2")   # controls / fit stats, not effects

compute_pct <- function(summary_path, denom_tbl) {
  readRDS(summary_path) %>%
    filter(!param %in% non_coef) %>%
    left_join(denom_tbl, by = "model") %>%
    mutate(pct_change = round(100 * mean / denominator, 2)) %>%
    transmute(model, param, outcome,
              estimate = mean, se_total, pval,
              denominator = round(denominator, 6), denom_n,
              pct_change)
}

# ---- main: current (post-02) run ------------------------------------------
denoms <- build_denominators("results/descriptives.rds")
pct    <- compute_pct("results/final_summary_iters.rds", denoms)

# flag any model whose denominator wasn't found (unexpected model name)
missing <- pct %>% filter(is.na(denominator)) %>% distinct(model)
if (nrow(missing) > 0) {
  warning("No denominator mapping for model(s): ",
          paste(missing$model, collapse = ", "))
}

saveRDS(pct, "results/pct_effects.rds")
write.csv(pct, "results/pct_effects.csv", row.names = FALSE)

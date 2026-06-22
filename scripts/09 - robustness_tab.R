# =============================================================================
# Robustness & Heterogeneity Table Data
# Exports the data behind each appendix robustness/heterogeneity table as .rds,
# mirroring the per-table .rds exports in 03 - figures_tables.R. The end-of-shift
# "overlap" models (treat/treat2 for stops; civ2/civ3/crim2/crim3 for citation
# rates) populate these tables.
#
# Inputs : results/robustness_*.rds, results/heterogeneity_officer_stops.rds
# Outputs: results/tables/*.rds
# =============================================================================

library(dplyr)

dir.create("results/tables", showWarnings = FALSE, recursive = TRUE)

treat_models   <- c("treat", "treat2")
civcrim_models <- c("civ2", "civ3", "crim2", "crim3")

# filter one results object to a table's models and save as .rds
save_tbl <- function(dat, models, file) {
  saveRDS(dplyr::filter(dat, model %in% models),
          file.path("results", "tables", file))
}

# ---- load results ----
ld  <- readRDS("results/robustness_listwise_deletion.rds")
wc  <- readRDS("results/robustness_worst_case_bounds.rds")      # holds wc_late_ & wc_early_
lag <- readRDS("results/robustness_lagged_final_summary.rds")   # models are un-prefixed
r7  <- readRDS("results/robustness_rolling_7day.rds")
r14 <- readRDS("results/robustness_rolling_14day.rds")
het <- readRDS("results/heterogeneity_officer_stops.rds")

# ---- standard robustness specifications ----
save_tbl(ld,  paste0("ld_",       treat_models),   "ld_treat.rds")
save_tbl(ld,  paste0("ld_",       civcrim_models), "ld_civcrim.rds")
save_tbl(wc,  paste0("wc_late_",  treat_models),   "wc_late_treat.rds")
save_tbl(wc,  paste0("wc_late_",  civcrim_models), "wc_late_civcrim.rds")
save_tbl(wc,  paste0("wc_early_", treat_models),   "wc_early_treat.rds")
save_tbl(wc,  paste0("wc_early_", civcrim_models), "wc_early_civcrim.rds")
save_tbl(lag, treat_models,   "lagged_treat.rds")    # lagged summary uses un-prefixed names
save_tbl(lag, civcrim_models, "lagged_civcrim.rds")

# ---- rolling windows (combine 7- and 14-day) ----
saveRDS(bind_rows(filter(r7,  model %in% paste0("roll7_",  treat_models)),
                  filter(r14, model %in% paste0("roll14_", treat_models))),
        "results/tables/rolling_treat.rds")
saveRDS(bind_rows(filter(r7,  model %in% paste0("roll7_",  civcrim_models)),
                  filter(r14, model %in% paste0("roll14_", civcrim_models))),
        "results/tables/rolling_civcrim.rds")

# ---- officer heterogeneity (end-of-shift models across activity terciles) ----
saveRDS(filter(het, grepl("(treat|treat2|civ2|civ3|crim2|crim3)$", model)),
        "results/tables/het_officer.rds")

cat("Robustness/heterogeneity table data written to results/tables/ (.rds):\n")
cat("  {ld, wc_late, wc_early, lagged}_{treat, civcrim}.rds\n")
cat("  rolling_{treat, civcrim}.rds\n")
cat("  het_officer.rds\n")

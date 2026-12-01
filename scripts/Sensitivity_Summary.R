#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# SENSITIVITY SUMMARY: SUPPLEMENTARY TABLE AND FIGURE
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 19 Nov 2026 (high risk of bias set follows the R1 re-audit;
#   footnote lists three or more trials with an Oxford comma)
#
# RUN ORDER: last. Run after the main analysis (Analysis_Meat_SRMA.R) and
# both sensitivity drivers (Sensitivity_Correlation.R, Sensitivity_ITT_PP.R).
# This script fits no models. It only reads their saved outputs.
#
# PURPOSE: put every sensitivity analysis of the overall pooled estimates in
# one place for Additional File 3 (requested by Jenn Peregoy, 12 Nov 2026):
#   - Main analysis (r = 0.85; completers for Griffin 2013 and Magkos 2022)
#   - Weight-loss phase only for the two phased trials
#   - Trials at high overall risk of bias excluded
#   - Within-subject correlation r = 0.70 and r = 0.95
#   - Both ITT (Griffin 2013 and Magkos 2022 ITT)
#   - Hartung-Knapp intervals (outcomes with k < 5 only)
#   - Leave-one-out summary (range of estimates; models whose reading changes)
# The "previous main" scenario (SA2 in Sensitivity_ITT_PP.R) is left out on
# purpose. It is the pre-12-Nov combination, reported in the response letter.
#
# INPUTS (all written by other scripts; nothing is retyped here):
#   output/results/<newest>/Model output/All_Results.xlsx
#   output/correlation_sensitivity/<newest>/Correlation_Sensitivity.xlsx
#   output/itt_pp_sensitivity/<newest>/ITT_PP_Sensitivity.xlsx
# The script stops if either sensitivity workbook was built against a
# different main run, so the table can never mix runs.
#
# OUTPUT: output/sensitivity_summary/ (gitignored, like all of output/)
#   Sensitivity_Summary.xlsx: Notes, Table_S5 (display table for Additional
#     File 3), Long_data (numbers behind every cell), LOO_detail
#   Sensitivity_Summary_Figure.png (300 dpi) and .pdf: the six outcomes with
#     k of 6 or more (Jenn Peregoy, 12 Nov 2026)
#   LOO_Heatmap.png (300 dpi) and .pdf: leave-one-out table for the same six
#     outcomes (Supplementary Figure 2). Replaces the Tableau version.
#
# ROW ORDER IN THE FIGURE: fixed, not by effect size. This is a deliberate
# exception to the project rule, approved by Jenn Peregoy on 12 Nov 2026.
# Every panel lists the analyses in the same order so readers can compare
# the same analysis across outcomes.
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Commit to the 'internal' branch when you finish.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0. SET WORKING DIRECTORY AND PACKAGES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Same project folder as the other scripts. Skipped if it does not exist
# (for example on another computer), in which case open the .Rproj first.
project_dir <- "/Users/jenniferperegoy/Library/CloudStorage/OneDrive-SharedLibraries-TraverseScience,Inc/Internal - Documents/Projects/2024-02 Meat SRMA/Database/Meat SRMA"
if (dir.exists(project_dir)) setwd(project_dir)

# Packages used here. Every dplyr verb is written as dplyr::verb() because
# Hmisc (loaded by other scripts in the same session) masks summarize().
library(dplyr)
library(readxl)
library(tidyr)
library(tibble)
library(ggplot2)

# Shared formatted Excel writer (styled headers, widths, number formats)
source("scripts/Excel_Output_Helpers.R")
# newest_sensitivity_folder(): finds the latest run of each sensitivity driver
source("scripts/Sensitivity_Output_Helpers.R")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1. SETTINGS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 1a. Which main run ####
# Newest folder in output/results/, the same rule as Summary Forest Plots.R
# and both sensitivity drivers. To pin a run, replace this line with its
# folder name, for example reference_run <- "20261112-1604".
reference_run <- tail(sort(list.dirs("output/results", recursive = FALSE,
                                     full.names = FALSE)), 1)
message("Main run: ", reference_run)

## 1b. Input and output paths ####
main_path <- file.path("output/results", reference_run, "Model output", "All_Results.xlsx")
# Each sensitivity driver writes one timestamped folder; use the newest of each
corr_path <- file.path(newest_sensitivity_folder("output/correlation_sensitivity"),
                       "Correlation_Sensitivity.xlsx")
itt_path  <- file.path(newest_sensitivity_folder("output/itt_pp_sensitivity"),
                       "ITT_PP_Sensitivity.xlsx")
out_dir   <- "output/sensitivity_summary"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Stop early, with a clear message, if any input is missing
missing_inputs <- c(main_path, corr_path, itt_path)[!file.exists(c(main_path, corr_path, itt_path))]
if (length(missing_inputs))
  stop("Missing input(s). Run the scripts that create them first:\n",
       paste(missing_inputs, collapse = "\n"))

## 1c. Outcomes: display names, units, and table order ####
# Order follows Table 4 of the manuscript. 'Outcome' must match the
# outcome names used in All_Results.xlsx.
# Body fat percentage uses "%" as in Table 4 (Jenn Peregoy, 12 Nov 2026). Its
# values are differences in percentage points; the table note and the figure
# caption say so.
outcome_info <- tibble::tribble(
  ~Outcome,                             ~Label,                          ~Unit,
  "Body weight",                        "Body weight",                   "kg",
  "Body fat mass",                      "Body fat mass",                 "kg",
  "Body fat",                           "Body fat percentage",           "%",
  "Body lean mass",                     "Body lean mass",                "kg",
  "BMI",                                "BMI",                           "kg/m²",
  "Central adiposity",                  "Central adiposity",             "SMD",
  "Waist circumference",                "Waist circumference",           "cm",
  "Hip circumference",                  "Hip circumference",             "cm",
  "Waist-hip ratio",                    "Waist-to-hip ratio",            "ratio",
  "Thigh muscle cross-sectional area",  "Thigh muscle CSA",              "% change",
  "Thigh muscle density",               "Thigh muscle density",          "% change",
  "Bone mineral density",               "Bone mineral density",          "SMD"
)

# Outcomes shown in the figure: those with k of 6 or more (Jenn, 12 Nov 2026).
# The table keeps all 12.
figure_outcomes <- c("Body weight", "Body fat mass", "Body lean mass",
                     "Body fat", "Waist circumference", "BMI")

## 1d. Analyses: labels in the fixed display order ####
analysis_labels <- c(
  main  = "Main analysis",
  phase = "Weight-loss phase only",
  rob   = "High risk of bias excluded",
  r070  = "r = 0.70",
  r095  = "r = 0.95",
  itt   = "Both ITT (Griffin, Magkos)",
  hk    = "Hartung-Knapp (k < 5)"
)

# Tolerance for the cross-check that every input used the same main run.
# All workbooks store estimates rounded to 2 or 3 decimals.
tol <- 0.006


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2. READ THE MAIN RUN ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Columns carried into the long table for every analysis
keep_cols <- c("Outcome", "k", "Effect", "CI_Lower", "CI_Upper", "P.random")

## 2a. Main analysis (overall pooled estimates) ####
main_est <- readxl::read_excel(main_path, sheet = "Overall") %>%
  dplyr::select(dplyr::all_of(keep_cols)) %>%
  dplyr::mutate(Analysis = "main")

## 2b. Weight-loss phase sensitivity (Poddar 0-6 mo, Benassi-Evans 0-12 wk) ####
phase_est <- readxl::read_excel(main_path, sheet = "Phase_Sens_Estimates") %>%
  dplyr::select(dplyr::all_of(keep_cols)) %>%
  dplyr::mutate(Analysis = "phase")

## 2c. High risk of bias excluded ####
# The excluded trials are whatever the main run rated High overall. After the
# R1 re-audit (19 Nov 2026) these are Griffin 2013, Magkos 2022, and Poddar 2013.
rob_est <- readxl::read_excel(main_path, sheet = "RoB_Sens_Estimates") %>%
  dplyr::select(dplyr::all_of(keep_cols)) %>%
  dplyr::mutate(Analysis = "rob")

# Names of the excluded trials, for the table footnote
high_rob_trials <- readxl::read_excel(main_path, sheet = "High_RoB_studies")$citation

## 2d. Hartung-Knapp (only outcomes with k < 5 were refit) ####
# Point estimates are the same as the main analysis; only the interval changes.
hk_est <- readxl::read_excel(main_path, sheet = "HK_Sensitivity") %>%
  dplyr::transmute(Outcome, k, Effect,
                   CI_Lower = CI_Lower_HK, CI_Upper = CI_Upper_HK,
                   P.random = P.random_HK, Analysis = "hk")

## 2e. Leave-one-out models (one row per omitted trial) ####
# Stored in Subgroup_Influence with Analysis_Type = "Influence".
loo <- readxl::read_excel(main_path, sheet = "Subgroup_Influence") %>%
  dplyr::filter(Analysis_Type == "Influence", Subgroup_Var == "LOO") %>%
  dplyr::select(Outcome, Omitted = Subgroup_Level, k, Effect, CI_Lower, CI_Upper, P.random)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 3. READ THE TWO SENSITIVITY WORKBOOKS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 3a. Check each workbook was built against this main run ####
# Both drivers record the main run's folder in their Notes sheet.
# A mismatch means a driver was run before the newest main run: re-run it.
check_main_run <- function(path, label) {
  notes <- readxl::read_excel(path, sheet = "Notes")
  if (!any(grepl(reference_run, notes$Description, fixed = TRUE)))
    stop(label, " was not built against main run ", reference_run,
         ". Re-run its driver, then this script.")
}
check_main_run(corr_path, "Correlation_Sensitivity.xlsx")
check_main_run(itt_path,  "ITT_PP_Sensitivity.xlsx")

## 3b. Within-subject correlation: r = 0.70 and r = 0.95 ####
# The workbook is wide (one column per r). Pull each r into the long layout.
corr_wide <- readxl::read_excel(corr_path, sheet = "Overall")
pull_r <- function(suffix, code) {
  corr_wide %>%
    dplyr::transmute(Outcome,
                     k        = .data[[paste0("k_", suffix)]],
                     Effect   = .data[[paste0("Effect_", suffix)]],
                     CI_Lower = .data[[paste0("CI_Lower_", suffix)]],
                     CI_Upper = .data[[paste0("CI_Upper_", suffix)]],
                     P.random = .data[[paste0("P.random_", suffix)]],
                     Analysis = code)
}
r070_est <- pull_r("r070", "r070")
r095_est <- pull_r("r095", "r095")

## 3c. Both ITT (SA1 in Sensitivity_ITT_PP.R) ####
itt_wide <- readxl::read_excel(itt_path, sheet = "Overall")
itt_est <- itt_wide %>%
  dplyr::transmute(Outcome, k = k_SA1, Effect = Effect_SA1,
                   CI_Lower = CI_Lower_SA1, CI_Upper = CI_Upper_SA1,
                   P.random = P.random_SA1, Analysis = "itt")

## 3d. Cross-check: the main estimates in each workbook match the main run ####
# Guards against a workbook from an older run that happens to mention the
# same folder name. Compares effect and both CI limits for every outcome.
cross_check <- function(wide, suffix, label) {
  chk <- main_est %>%
    dplyr::inner_join(wide %>% dplyr::select(Outcome,
                                             e  = dplyr::all_of(paste0("Effect_", suffix)),
                                             lo = dplyr::all_of(paste0("CI_Lower_", suffix)),
                                             hi = dplyr::all_of(paste0("CI_Upper_", suffix))),
                      by = "Outcome")
  bad <- with(chk, abs(Effect - e) > tol | abs(CI_Lower - lo) > tol | abs(CI_Upper - hi) > tol)
  if (nrow(chk) != nrow(main_est) || any(bad))
    stop(label, ": main-analysis values do not match ", reference_run, " for ",
         paste(chk$Outcome[bad], collapse = ", "))
}
cross_check(corr_wide, "r085", "Correlation_Sensitivity.xlsx")
cross_check(itt_wide,  "main", "ITT_PP_Sensitivity.xlsx")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 4. LONG TABLE OF ALL ANALYSES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# One row per outcome x analysis. 'Excludes_zero' marks a 95% CI that does
# not include zero; 'Reading_changes' marks a row whose status differs from
# the main analysis for that outcome.
long <- dplyr::bind_rows(main_est, phase_est, rob_est, r070_est, r095_est,
                         itt_est, hk_est) %>%
  dplyr::mutate(Excludes_zero = CI_Lower > 0 | CI_Upper < 0) %>%
  dplyr::group_by(Outcome) %>%
  dplyr::mutate(Reading_changes = Excludes_zero != Excludes_zero[Analysis == "main"]) %>%
  dplyr::ungroup() %>%
  dplyr::inner_join(outcome_info, by = "Outcome") %>%
  dplyr::mutate(Outcome  = factor(Outcome, levels = outcome_info$Outcome),
                Analysis = factor(Analysis, levels = names(analysis_labels))) %>%
  dplyr::arrange(Outcome, Analysis)

# Every outcome must have exactly one main, phase, rob, r070, r095, and itt row
expected <- setdiff(names(analysis_labels), "hk")
counts <- long %>% dplyr::filter(Analysis %in% expected) %>% dplyr::count(Outcome)
stopifnot(nrow(counts) == nrow(outcome_info), all(counts$n == length(expected)))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 5. LEAVE-ONE-OUT SUMMARY ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# For each outcome: the range of point estimates across leave-one-out models,
# and how many models change the reading (CI excludes zero in the model but
# not in the main analysis, or the reverse). Individual models are in
# Supplementary Figure 2 and in the LOO_detail sheet.
main_status <- main_est %>%
  dplyr::transmute(Outcome, main_excl = CI_Lower > 0 | CI_Upper < 0)

loo_detail <- loo %>%
  dplyr::left_join(main_status, by = "Outcome") %>%
  dplyr::mutate(Excludes_zero   = CI_Lower > 0 | CI_Upper < 0,
                Reading_changes = Excludes_zero != main_excl) %>%
  dplyr::select(-main_excl)

loo_summary <- loo_detail %>%
  dplyr::group_by(Outcome) %>%
  dplyr::summarise(LOO_models  = dplyr::n(),
                   LOO_min     = min(Effect),
                   LOO_max     = max(Effect),
                   LOO_changed = sum(Reading_changes),
                   LOO_changed_trials = paste(Omitted[Reading_changes], collapse = "; "),
                   .groups = "drop")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 6. DISPLAY TABLE FOR ADDITIONAL FILE 3 ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Text cell "estimate [lower, upper]" with 2 decimals and true minus signs,
# matching the manuscript and Table 4. All inputs are already stored at 2
# decimals, so more decimals would show precision the inputs do not have.
# sprintf("%.*f") takes the number of decimals per value, so d can vary by row.
# "\u2212" is the true minus sign used in the manuscript.
# minus = FALSE keeps the plain hyphen, used in the figure: the default PDF
# device cannot draw the true minus sign, and ggplot axis labels use hyphens.
fmt_num <- function(x, d, minus = TRUE) {
  x <- round(x, d)
  x[!is.na(x) & x == 0] <- 0   # turn -0 into 0, so -0.001 prints as 0.00, not -0.00
  out <- sprintf("%.*f", as.integer(d), x)
  if (minus) gsub("-", "\u2212", out) else out
}
fmt_ci  <- function(e, lo, hi, d, minus = TRUE)
  paste0(fmt_num(e, d, minus), " [", fmt_num(lo, d, minus), ", ", fmt_num(hi, d, minus), "]")
digits_for <- function(outcome) rep(2, length(outcome))   # one place to change decimals

# One cell per outcome x analysis. High-RoB cells also show k, because that
# analysis drops trials. Hartung-Knapp cells are blank for k of 5 or more.
cells <- long %>%
  dplyr::mutate(d    = digits_for(as.character(Outcome)),
                Cell = fmt_ci(Effect, CI_Lower, CI_Upper, d),
                Cell = ifelse(Analysis == "rob", paste0(Cell, "; k = ", k), Cell)) %>%
  dplyr::select(Outcome, Analysis, Cell)

table_s5 <- cells %>%
  tidyr::pivot_wider(names_from = Analysis, values_from = Cell) %>%
  dplyr::left_join(main_est %>% dplyr::select(Outcome, k_main = k) %>%
                     dplyr::mutate(Outcome = factor(Outcome, levels = outcome_info$Outcome)),
                   by = "Outcome") %>%
  dplyr::left_join(loo_summary %>%
                     dplyr::mutate(Outcome = factor(Outcome, levels = outcome_info$Outcome)),
                   by = "Outcome") %>%
  dplyr::left_join(outcome_info %>%
                     dplyr::mutate(Outcome = factor(Outcome, levels = outcome_info$Outcome)),
                   by = "Outcome") %>%
  dplyr::mutate(
    hk  = ifelse(is.na(hk), "n/a", hk),
    d   = digits_for(as.character(Outcome)),
    LOO = paste0(fmt_num(LOO_min, d), " to ", fmt_num(LOO_max, d),
                 "; ", LOO_changed, " of ", LOO_models)
  ) %>%
  dplyr::arrange(Outcome) %>%
  dplyr::transmute(`Outcome (unit)` = paste0(Label, " (", Unit, ")"),
                   k = k_main,
                   !!!rlang::set_names(rlang::syms(names(analysis_labels)), analysis_labels),
                   `Leave-one-out: range; reading changes` = LOO)

# Table notes, written under the table in the workbook and reused in Word
table_notes <- c(
  "Values are pooled mean differences (or SMD) with 95% CIs from random-effects models (REML). Body fat percentage values are differences in percentage points.",
  "Main analysis: within-subject correlation r = 0.85; completers for Griffin 2013 and Magkos 2022.",
  "Weight-loss phase only: Poddar 2013 at 0 to 6 months and Benassi-Evans 2009 at 0 to 12 weeks, instead of the whole trial.",
  # List the trials in plain English: "A and B", or "A, B, and C" (Oxford comma)
  paste0("High risk of bias excluded: ",
         if (length(high_rob_trials) <= 2) {
           paste(high_rob_trials, collapse = " and ")
         } else {
           paste0(paste(head(high_rob_trials, -1), collapse = ", "), ", and ",
                  tail(high_rob_trials, 1))
         }, "."),
  "r = 0.70 and r = 0.95: within-subject correlation used to compute change-score SDs where trials did not report them.",
  "Both ITT: Griffin 2013 intention-to-treat values (last observation carried forward) and Magkos 2022 intention-to-treat values (multiple imputation).",
  "Hartung-Knapp: intervals refit with the Hartung-Knapp method for outcomes with fewer than five trials; point estimates are unchanged. n/a, not applicable (k of 5 or more).",
  "Leave-one-out: range of pooled estimates with each trial omitted in turn, and the number of models in which the 95% CI changes from excluding to including zero, or the reverse, relative to the main analysis.",
  "Bold: 95% CI excludes zero."
)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 7. WRITE THE WORKBOOK ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 7a. Notes sheet ####
notes <- tibble::tibble(
  Item = c("Run date", "Main run", "Correlation workbook", "ITT workbook",
           "Table_S5", "Long_data", "LOO_detail", "Shading"),
  Description = c(
    format(Sys.time(), "%Y-%m-%d %H:%M"),
    file.path("output/results", reference_run),
    corr_path, itt_path,
    "Display table for Additional File 3. Bold cells: 95% CI excludes zero.",
    "Numbers behind every Table_S5 cell. Reading_changes = TRUE where the CI status differs from the main analysis.",
    "Every leave-one-out model, with the omitted trial.",
    "Shaded cells in Long_data and LOO_detail: 95% CI excludes zero (p < 0.05). A reading aid only."
  )
)

## 7b. Numeric sheets ####
long_out <- long %>%
  dplyr::mutate(Analysis = unname(analysis_labels[as.character(Analysis)]),
                Outcome  = as.character(Outcome)) %>%
  dplyr::select(Outcome, Unit, Analysis, k, Effect, CI_Lower, CI_Upper,
                P.random, Excludes_zero, Reading_changes)

# Table notes go two rows under the display table, in the first column
table_s5_out <- dplyr::bind_rows(
  table_s5,
  tibble::tibble(`Outcome (unit)` = c("", table_notes))
)

xlsx_path <- file.path(out_dir, "Sensitivity_Summary.xlsx")
write_formatted_workbook(
  sheets = list(Table_S5 = table_s5_out, Long_data = long_out, LOO_detail = loo_detail),
  path   = xlsx_path,
  notes  = notes
)

## 7c. Bold the Table_S5 cells whose 95% CI excludes zero ####
# The shared writer shades numeric CI columns only, and Table_S5 holds text.
# Reopen the NEW file (never the master database) and bold those cells.
bold_map <- long %>%
  dplyr::filter(Excludes_zero) %>%
  dplyr::transmute(row = match(as.character(Outcome), outcome_info$Outcome) + 1,   # +1 for header
                   col = match(analysis_labels[as.character(Analysis)], names(table_s5)))
wb <- openxlsx::loadWorkbook(xlsx_path)
bold <- openxlsx::createStyle(textDecoration = "bold")
for (i in seq_len(nrow(bold_map)))
  openxlsx::addStyle(wb, "Table_S5", bold, rows = bold_map$row[i], cols = bold_map$col[i],
                     stack = TRUE)
# Wrap the long notes text and widen the table columns for reading
openxlsx::setColWidths(wb, "Table_S5", cols = 1, widths = 34)
openxlsx::setColWidths(wb, "Table_S5", cols = 3:ncol(table_s5), widths = 24)
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
repair_xlsx_links(xlsx_path)      # same post-save checks as the shared writer
check_xlsx_integrity(xlsx_path)
message("Wrote ", xlsx_path)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 8. FIGURE: SIX OUTCOMES WITH k OF 6 OR MORE ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 8a. Data for the figure ####
# Hartung-Knapp does not apply to these outcomes (all have k of 6 or more).
# Rows run top to bottom in the fixed order of analysis_labels.
fig_levels <- analysis_labels[setdiff(names(analysis_labels), "hk")]

fig_data <- long %>%
  dplyr::filter(as.character(Outcome) %in% figure_outcomes, Analysis != "hk") %>%
  dplyr::mutate(
    Panel    = factor(paste0(Label, " (", Unit, ")"),
                      levels = paste0(outcome_info$Label, " (", outcome_info$Unit, ")")),
    Row      = factor(fig_levels[as.character(Analysis)], levels = rev(fig_levels)),
    Is_main  = Analysis == "main",
    Text     = fmt_ci(Effect, CI_Lower, CI_Upper, 2, minus = FALSE)
  )

# Main-analysis CI for each panel, drawn as a shaded band behind the rows
band <- fig_data %>%
  dplyr::filter(Is_main) %>%
  dplyr::select(Panel, CI_Lower, CI_Upper)

# Room on the right of each panel for the "estimate [CI]" labels. Labels sit
# at a fixed x per panel; geom_blank widens the panel to fit them.
label_pos <- fig_data %>%
  dplyr::group_by(Panel) %>%
  dplyr::summarise(x_lo  = min(CI_Lower, 0),
                   x_hi  = max(CI_Upper, 0),
                   span  = x_hi - x_lo,
                   x_lab = x_hi + 0.08 * span,
                   x_end = x_hi + 0.85 * span,
                   .groups = "drop")
fig_data <- fig_data %>% dplyr::left_join(label_pos, by = "Panel")

## 8b. Draw ####
# Tick marks for each panel: pretty breaks across the estimate area only.
# The right part of each panel (about 45% of its width) holds the labels.
data_breaks <- function(lims) {
  data_hi <- lims[1] + (lims[2] - lims[1]) / 1.9
  b <- pretty(c(lims[1], data_hi), n = 4)
  b[b >= lims[1] & b <= data_hi + 0.05 * (lims[2] - lims[1])]
}

main_col  <- "#0E6B7A"   # Traverse teal, as in the workbook headers
other_col <- "gray35"

p <- ggplot2::ggplot(fig_data, ggplot2::aes(x = Effect, y = Row)) +
  # Main-analysis 95% CI as a light band, so every row can be read against it
  ggplot2::geom_rect(data = band, inherit.aes = FALSE,
                     ggplot2::aes(xmin = CI_Lower, xmax = CI_Upper, ymin = -Inf, ymax = Inf),
                     fill = main_col, alpha = 0.10) +
  # Line of no effect
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "gray55") +
  # Estimate and 95% CI for each analysis; the main analysis is larger and teal
  ggplot2::geom_errorbar(ggplot2::aes(xmin = CI_Lower, xmax = CI_Upper, color = Is_main),
                         width = 0.25, linewidth = 0.6, orientation = "y") +
  ggplot2::geom_point(ggplot2::aes(color = Is_main, size = Is_main), shape = 15) +
  # Numbers to the right of each panel
  ggplot2::geom_text(ggplot2::aes(x = x_lab, label = Text, fontface = ifelse(Is_main, "bold", "plain")),
                     hjust = 0, size = 2.7, color = "gray15") +
  ggplot2::geom_blank(ggplot2::aes(x = x_end)) +
  ggplot2::facet_wrap(~ Panel, ncol = 2, scales = "free_x") +
  # Axis ticks only under the estimates, not under the label area
  ggplot2::scale_x_continuous(breaks = data_breaks) +
  ggplot2::scale_color_manual(values = c(`TRUE` = main_col, `FALSE` = other_col), guide = "none") +
  ggplot2::scale_size_manual(values = c(`TRUE` = 2.8, `FALSE` = 2.0), guide = "none") +
  ggplot2::labs(x = "Pooled difference, meat vs. comparator (95% CI)", y = NULL) +
  ggplot2::theme_bw(base_size = 10) +
  ggplot2::theme(panel.grid         = ggplot2::element_blank(),
                 strip.background   = ggplot2::element_rect(fill = "gray95"),
                 strip.text         = ggplot2::element_text(face = "bold", size = 9),
                 axis.text.y        = ggplot2::element_text(color = "gray15"))

## 8c. Save ####
png_path <- file.path(out_dir, "Sensitivity_Summary_Figure.png")
pdf_path <- file.path(out_dir, "Sensitivity_Summary_Figure.pdf")
ggplot2::ggsave(png_path, p, width = 11, height = 8.5, dpi = 300)
ggplot2::ggsave(pdf_path, p, width = 11, height = 8.5)
message("Wrote ", png_path, " and ", pdf_path)

# Suggested caption for Additional File 3 (edit in Word, not here):
# "Supplementary Figure 15. Sensitivity analyses for the six outcomes reported
#  by six or more trials. Squares and bars show pooled estimates and 95% CIs.
#  The teal row and shaded band show the main analysis. Body fat percentage
#  values are differences in percentage points. Leave-one-out models
#  are shown in Supplementary Figure 2. Rows are in the same order in every
#  panel so analyses can be compared across outcomes."



#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 9. LEAVE-ONE-OUT HEAT MAP (SUPPLEMENTARY FIGURE 2) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Rebuilds the leave-one-out table that was made in Tableau, from this run's
# numbers, so it can be regenerated whenever the main analysis changes.
# Layout follows the Tableau version (Jenn Peregoy, 12 Nov 2026): one column
# per outcome, the main analysis on top, then one row per omitted trial in
# alphabetical order. This is a table, not a forest plot, so rows are not
# ordered by effect size. Each cell shows "estimate (k)" and the 95% CI; a
# star marks an interval that excludes zero. Fill colour = direction of the
# estimate and whether its 95% CI excludes zero.

## 9a. Data ####
# Column order and labels as in the Tableau version
loo_cols <- c("Body weight"         = "Body weight\n(kg)",
              "BMI"                 = "BMI\n(kg/m\u00b2)",
              "Body fat"            = "Body fat\n(%)",
              "Body fat mass"       = "Body fat mass\n(kg)",
              "Body lean mass"      = "Body lean mass\n(kg)",
              "Waist circumference" = "Waist\ncircumference\n(cm)")

# Main row plus one row per leave-one-out model, for the six outcomes only
heat <- dplyr::bind_rows(
  main_est %>%
    dplyr::filter(Outcome %in% names(loo_cols)) %>%
    dplyr::transmute(Outcome, Row = "All", Group = "Main", k, Effect, CI_Lower, CI_Upper),
  loo_detail %>%
    dplyr::filter(Outcome %in% names(loo_cols)) %>%
    dplyr::transmute(Outcome, Row = Omitted, Group = "Leave-one-out analysis",
                     k, Effect, CI_Lower, CI_Upper)
) %>%
  dplyr::mutate(
    Excl  = CI_Lower > 0 | CI_Upper < 0,
    # Fill category: direction of the estimate x whether the CI excludes zero
    Fill  = factor(paste0(ifelse(Effect < 0, "Negative", "Positive"), ", ",
                          ifelse(Excl, "yes", "no")),
                   levels = c("Negative, yes", "Negative, no", "Positive, no", "Positive, yes")),
    # Cell text: estimate with a star if the CI excludes zero, k in brackets,
    # then the interval on a second line. Plain hyphens, as in the forest plots.
    Label = paste0(sprintf("%.2f", Effect), ifelse(Excl, "*", ""), " (", k, ")\n",
                   "[", sprintf("%.2f", CI_Lower), ", ", sprintf("%.2f", CI_Upper), "]"),
    Col   = factor(loo_cols[Outcome], levels = loo_cols),
    Group = factor(Group, levels = c("Main", "Leave-one-out analysis"))
  )

# Trials in alphabetical order from top to bottom (ggplot draws y upward)
trial_levels <- sort(unique(heat$Row[heat$Group != "Main"]))
heat <- heat %>%
  dplyr::mutate(Row = factor(Row, levels = rev(c("All", trial_levels))))

## 9b. Draw ####
# Dark fills get white text so the numbers stay readable
heat_fill <- c("Negative, yes" = "#C0502A", "Negative, no" = "#FDC68C",
               "Positive, no"  = "#BCDDF0", "Positive, yes" = "#2C7BB6")
heat <- heat %>%
  dplyr::mutate(Text_col = ifelse(Fill %in% c("Negative, yes", "Positive, yes"), "white", "gray10"))

p_loo <- ggplot2::ggplot(heat, ggplot2::aes(x = Col, y = Row)) +
  ggplot2::geom_tile(ggplot2::aes(fill = Fill), color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = Label, color = Text_col), size = 2.7, lineheight = 0.95) +
  ggplot2::scale_color_identity() +
  ggplot2::scale_fill_manual(values = heat_fill, drop = FALSE,
                             name = "Direction,\n95% CI excludes 0") +
  ggplot2::scale_x_discrete(position = "top") +
  # Main row and the leave-one-out rows in separate bands, labelled on the left
  ggplot2::facet_grid(Group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  ggplot2::labs(x = NULL, y = NULL, title = "Leave-one-out analysis") +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(panel.grid       = ggplot2::element_blank(),
                 strip.placement  = "outside",
                 strip.text.y.left = ggplot2::element_text(angle = 90, size = 9),
                 axis.text.x.top  = ggplot2::element_text(size = 9, color = "gray15"),
                 axis.text.y      = ggplot2::element_text(size = 9, color = "gray15"),
                 legend.position  = "right",
                 plot.title       = ggplot2::element_text(size = 13),
                 plot.title.position = "plot")

## 9c. Save ####
# 9 x 8 inches keeps the aspect ratio of the picture frame in Additional File 3
loo_png <- file.path(out_dir, "LOO_Heatmap.png")
loo_pdf <- file.path(out_dir, "LOO_Heatmap.pdf")
ggplot2::ggsave(loo_png, p_loo, width = 9, height = 8, dpi = 300, bg = "white")
ggplot2::ggsave(loo_pdf, p_loo, width = 9, height = 8)
message("Wrote ", loo_png, " and ", loo_pdf)

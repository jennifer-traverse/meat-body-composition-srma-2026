#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# ITT VS. COMPLETERS SENSITIVITY ANALYSES
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 13 Nov 2026 (one folder; model output only, no plots)
#
# RUN ORDER: optional, after the main analysis. Requested by Jenn Peregoy,
# 12 Nov 2026 (Reviewer 1, comment R1.3).
#
# PURPOSE: only two included trials report both an intention-to-treat (ITT)
# and a completers analysis: Griffin 2013 and Magkos 2022. The main analysis
# uses completers for both (decided by Jenn Peregoy and Stephen Fleming,
# 12 Nov 2026; see section 1b of the cleaning script). This script reruns the
# full pipeline twice to show what the other choices would give:
#   SA1 "Both ITT":       Griffin 2013 ITT (last observation carried forward,
#                         as entered in the database) and Magkos 2022 ITT with
#                         multiple imputation (Supplementary Table 5).
#   SA2 "Previous main":  Griffin 2013 ITT and Magkos 2022 completers, the
#                         combination used before 12 Nov 2026.
# Formica 2020 and Daly 2014 describe ITT analyses but report observed data
# only; Sayer 2017 reports ITT only. None of them can be switched.
# Details: Writing/Memos/Meat_SRMA_ITT_PP_Check_2026-11-09.md.
#
# HOW IT WORKS: the master database is never changed. Each scenario passes a
# function (group_data_override_fn) to the cleaning script, which swaps the
# Group Data values in memory right after reading them. The rebuilt datasets
# and the full analysis runs are made in a temporary _staging folder under
# output/itt_pp_sensitivity/, never in data/ or output/results/. Overrides
# live only inside the private environments used here, so clicking Source in
# either script later still runs the main analysis.
#
# OUTPUT: one folder per run, output/itt_pp_sensitivity/<timestamp>/
#   (gitignored, like all of output/). It holds the whole analysis:
#   ITT_PP_Sensitivity.xlsx: comparison sheets (Overall, Protein_subgroup,
#     Study_level, Inputs), then every results sheet for both scenarios,
#     stacked with a Scenario column (Full_Overall, Full_Subgroup_Influence, ...)
#   Meat_Analytic_Dataset_ITT_PP_sensitivity.xlsx: rebuilt datasets, one sheet
#     per scenario (SA1_bothITT, SA2_previousMain)
#   No plots: only the model output is needed (Jenn Peregoy, 13 Nov 2026), so
#   the analysis runs with skip_plots_override = TRUE, and the two comparison
#   figures this script used to draw were removed (Supplementary Figure 15 from
#   Sensitivity_Summary.R replaces them; the code is in git history, 5985cf1).
#   The _staging folder is removed once everything is gathered.
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Commit to the 'internal' branch when you finish.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0. SET WORKING DIRECTORY AND PACKAGES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

project_dir <- "/Users/jenniferperegoy/Library/CloudStorage/OneDrive-SharedLibraries-TraverseScience,Inc/Internal - Documents/Projects/2024-02 Meat SRMA/Database/Meat SRMA"
if (dir.exists(project_dir)) setwd(project_dir)

# Only the packages this driver uses directly; the sourced scripts load their own
library(dplyr)
library(readxl)
library(tibble)

# Formatted Excel writer shared by all scripts
source("scripts/Excel_Output_Helpers.R")
# Gathers the scenario runs into one analysis folder (one workbook, one
# dataset workbook, one set of plot folders)
source("scripts/Sensitivity_Output_Helpers.R")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1. SETTINGS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Main run to compare against: by default the newest folder in output/results/
# (the same rule Summary Forest Plots.R uses). To pin a run, replace this line
# with its folder name, for example reference_run <- "20261112-1500".
reference_run <- tail(sort(list.dirs("output/results", recursive = FALSE,
                                     full.names = FALSE)), 1)
message("Comparing against main run: ", reference_run)

# One folder for this whole sensitivity analysis, with a _staging subfolder
# for the two pipeline runs (removed at the end)
sens_root <- "output/itt_pp_sensitivity"
sens      <- new_sensitivity_folder(sens_root)
message("Output folder: ", sens$out_dir)

# Statistics carried into the comparison tables
est_cols <- c("k", "Effect", "CI_Lower", "CI_Upper", "P.random", "I2", "Tau2_betw")

# Analysis labels, in display order
analysis_labels <- c(main = "Main: completers (Griffin, Magkos)",
                     SA1  = "SA1: both ITT",
                     SA2  = "SA2: previous main (Griffin ITT, Magkos completers)")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2. REPLACEMENT VALUES FROM THE PAPERS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 2a. Griffin 2013 ####
# No values here. The cleaning script uses Griffin's 12-month completers by
# default (section 1b). Setting griffin_population_override = "ITT" makes it
# keep the database's ITT rows ("All participants", Table 2).

## 2b. Magkos 2022: ITT with multiple imputation (Supplementary Table 5) ####
# Source: Magkos F, et al. Am J Clin Nutr. 2022, Supplementary Table 5: means
# with SE for all 108 randomized (B25 n = 56, B150 n = 52; 20 and 19 imputed).
# Times: 0 = baseline, 8 = after weight loss, 21 = after weight maintenance.
# SD = SE x sqrt(n), the same conversion the database uses for the PP rows.
magkos_itt <- tibble::tribble(
  ~measure_reported,          ~group_id, ~v0,   ~se0,  ~v8,   ~se8, ~v21,  ~se21,
  "Weight",                   "B25",     101.0, 1.5,   87.5,  1.3,  83.8,  1.1,
  "Weight",                   "B150",    100.7, 1.6,   87.0,  1.3,  86.0,  1.2,
  "BMI",                      "B25",      33.8, 0.4,   29.4,  0.3,  28.4,  0.3,
  "BMI",                      "B150",     33.4, 0.4,   29.1,  0.3,  28.6,  0.3,
  "Body fat",                 "B25",      42.0, 0.6,   37.3,  0.7,  34.5,  0.7,
  "Body fat",                 "B150",     40.9, 0.6,   36.2,  0.7,  33.0,  0.7,
  "Fat mass",                 "B25",      42.3, 1.1,   32.6,  0.9,  28.8,  0.8,
  "Fat mass",                 "B150",     41.0, 1.1,   31.4,  0.9,  28.3,  0.8,
  "Lean mass",                "B25",      55.8, 0.8,   52.0,  0.8,  52.3,  0.9,
  "Lean mass",                "B150",     56.6, 0.8,   52.7,  0.8,  54.9,  0.9,
  "Visceral adipose tissue",  "B25",      1863, 105,   1168,  72,   986,   66,
  "Visceral adipose tissue",  "B150",     1802, 109,   1148,  75,   1070,  69,
  "Waist circumference",      "B25",     109.4, 1.3,   97.2,  1.0,  94.4,  0.9,
  "Waist circumference",      "B150",    107.5, 1.3,   97.1,  1.0,  95.6,  1.0,
  "Hip circumference",        "B25",     114.1, 1.1,  107.5,  0.9, 105.6,  0.8,
  "Hip circumference",        "B150",    113.9, 1.1,  107.5,  1.0, 105.7,  0.8,
  "Waist-to-hip ratio",       "B25",      0.96, 0.01,  0.90,  0.01, 0.91,  0.01,
  "Waist-to-hip ratio",       "B150",     0.95, 0.01,  0.91,  0.01, 0.92,  0.01
) %>%
  tidyr::pivot_longer(c(v0, v8, v21, se0, se8, se21),
                      names_to = c(".value", "time"),
                      names_pattern = "(v|se)(\\d+)") %>%
  dplyr::mutate(time  = as.numeric(time),
                n     = ifelse(group_id == "B25", 56, 52),
                value = v, se = se, sd = se * sqrt(n)) %>%
  dplyr::select(measure_reported, group_id, time, n, value, se, sd)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 3. OVERRIDE FUNCTIONS (APPLIED TO GROUP DATA IN MEMORY) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Group Data value columns are read as text, so new values are written as text.
# Converted columns are rescaled with the row's own factor (for example g to kg
# for visceral fat), so units stay exactly as the database had them.
num <- function(x) suppressWarnings(as.numeric(x))
chr <- function(x) ifelse(is.na(x), NA_character_, format(x, digits = 15, trim = TRUE))

## set_row: write new n and statistics into one matched row ####
set_row <- function(d, i, n, value, se = NA, sd = NA, lower = NA, upper = NA) {
  f <- num(d$value_converted[i]) / num(d$value[i])          # conversion factor
  if (!is.finite(f)) f <- 1
  d$n[i]               <- n
  d$value[i]           <- chr(value);     d$value_converted[i] <- chr(value * f)
  d$se[i]              <- chr(se);        d$se_converted[i]    <- chr(se * f)
  d$sd[i]              <- chr(sd);        d$sd_converted[i]    <- chr(sd * f)
  d$lower[i]           <- chr(lower);     d$lower_converted[i] <- chr(lower * f)
  d$upper[i]           <- chr(upper);     d$upper_converted[i] <- chr(upper * f)
  d
}

## magkos_to_itt: used in SA1 ####
# Replaces the 54 PP summary rows (Table 3) with the ITT values. The
# analytical-population label ("PP") is kept so joins work unchanged; the run
# folder and file names say ITT.
magkos_to_itt <- function(d) {
  for (j in seq_len(nrow(magkos_itt))) {
    r <- magkos_itt[j, ]
    i <- which(d$citation == "Magkos 2022" & d$comparison == "Summary" &
                 d$measure_domain == "Outcome" & num(d$time) == r$time &
                 d$group_id == r$group_id & d$measure_reported == r$measure_reported)
    if (length(i) != 1) stop("Magkos row not matched exactly once: ",
                             r$group_id, " / ", r$measure_reported, " / ", r$time)
    d <- set_row(d, i, n = r$n, value = r$value, se = r$se, sd = r$sd,
                 lower = r$value - r$sd, upper = r$value + r$sd)
  }
  d
}

scenarios <- list(
  SA1 = list(label = "SA1_bothITT",      griffin = "ITT", fn = magkos_to_itt),
  SA2 = list(label = "SA2_previousMain", griffin = "ITT", fn = NULL)
)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 4. RUN EACH SCENARIO THROUGH THE FULL PIPELINE ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

run_scenario <- function(sc) {
  message("==== ITT/PP sensitivity: ", sc$label, " ====")
  ds_path <- file.path(sens$staging, paste0("Meat_Analytic_Dataset_", sc$label, ".xlsx"))

  # Step 1: cleaning script with the override, in its own environment
  env_clean <- new.env()
  assign("griffin_population_override", sc$griffin, envir = env_clean)
  if (!is.null(sc$fn)) assign("group_data_override_fn", sc$fn, envir = env_clean)
  assign("analytic_out_path_override",  ds_path,    envir = env_clean)
  source("scripts/Creation_of_Meat_Analytic_Dataset.R", local = env_clean)

  # Step 2: analysis script on the rebuilt dataset, in its own environment
  env_an <- new.env()
  assign("analysis_input_override", ds_path, envir = env_an)
  assign("run_label_override",      sc$label, envir = env_an)
  assign("results_root_override",   file.path(sens$staging, "runs"), envir = env_an)
  assign("skip_plots_override",     TRUE,     envir = env_an)   # model output only
  source("scripts/Analysis_Meat_SRMA.R", local = env_an)

  list(label     = sc$label,
       dataset   = ds_path,
       run_dir   = get("output_dir", envir = env_an),
       overall   = get("summary_main_outcomes", envir = env_an),
       subgroups = get("summary_subgroup_outcomes", envir = env_an))
}

# Normally both scenarios are run here. For checking the tables and figures
# without rerunning, results can be supplied in itt_pp_supplied_runs (a list
# shaped like the output of run_scenario); nothing else uses that name.
sens_runs <- if (exists("itt_pp_supplied_runs", inherits = FALSE)) {
  itt_pp_supplied_runs
} else {
  lapply(scenarios, run_scenario)
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 5. READ THE MAIN RUN ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

ref_xlsx <- file.path("output/results", reference_run, "Model output", "All_Results.xlsx")
if (!file.exists(ref_xlsx)) stop("Reference run not found: ", ref_xlsx)
ref_overall   <- readxl::read_excel(ref_xlsx, sheet = "Overall")
ref_subgroups <- readxl::read_excel(ref_xlsx, sheet = "Subgroup_Influence")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 6. COMPARISON TABLES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## Helpers ####
# widen: keep the estimate columns and suffix them with the analysis label
widen <- function(df, lab, by) {
  df %>%
    dplyr::select(dplyr::all_of(by), dplyr::any_of(est_cols)) %>%
    dplyr::rename_with(~ paste0(.x, "_", lab), -dplyr::all_of(by))
}
# excludes_zero: TRUE when the 95% CI lies entirely above or below zero
excludes_zero <- function(lo, hi) !is.na(lo) & !is.na(hi) & (lo > 0 | hi < 0)
# side_by_side: each statistic for main, SA1, SA2 next to each other
side_by_side <- function(df, by) {
  cols <- as.vector(t(outer(est_cols, names(analysis_labels), paste, sep = "_")))
  df %>% dplyr::select(dplyr::all_of(by), dplyr::any_of(cols), dplyr::everything())
}
# add_shifts: change in estimate vs. main, and whether the CI reading changes
add_shifts <- function(df) {
  df %>% dplyr::mutate(
    Shift_SA1 = round(Effect_SA1 - Effect_main, 2),
    Shift_SA2 = round(Effect_SA2 - Effect_main, 2),
    Reading_changes_SA1 = excludes_zero(CI_Lower_SA1, CI_Upper_SA1) !=
                          excludes_zero(CI_Lower_main, CI_Upper_main),
    Reading_changes_SA2 = excludes_zero(CI_Lower_SA2, CI_Upper_SA2) !=
                          excludes_zero(CI_Lower_main, CI_Upper_main)
  )
}

## 6a. Overall pooled estimates ####
cmp_overall <- widen(ref_overall, "main", "Outcome") %>%
  dplyr::left_join(widen(sens_runs$SA1$overall, "SA1", "Outcome"), by = "Outcome") %>%
  dplyr::left_join(widen(sens_runs$SA2$overall, "SA2", "Outcome"), by = "Outcome") %>%
  add_shifts() %>%
  side_by_side("Outcome") %>%
  dplyr::arrange(dplyr::desc(k_main), Outcome)

## 6b. Protein-matched vs. higher-protein subgroups ####
# Griffin and Magkos are both in the higher-protein group, so this is where
# the two scenarios can move the paper's central contrast.
sub_by  <- c("Outcome", "Subgroup_Level")
pm_only <- function(df) dplyr::filter(df, Subgroup_Var == "protein_matched",
                                      is.na(Subgroup_Level) | Subgroup_Level != "All")
cmp_protein <- widen(pm_only(ref_subgroups), "main", sub_by) %>%
  dplyr::left_join(widen(pm_only(sens_runs$SA1$subgroups), "SA1", sub_by), by = sub_by) %>%
  dplyr::left_join(widen(pm_only(sens_runs$SA2$subgroups), "SA2", sub_by), by = sub_by) %>%
  add_shifts() %>%
  side_by_side(sub_by) %>%
  dplyr::arrange(Outcome, Subgroup_Level)

## 6c. Study-level effect sizes for the switched trials ####
# Shows how each trial's own mean difference and SE moved, outcome by outcome
read_trial_rows <- function(path, lab) {
  readxl::read_excel(path, sheet = 1) %>%
    dplyr::rename_with(tolower) %>%
    dplyr::filter(citation %in% c("Griffin 2013", "Magkos 2022"),
                  !grepl("^weight loss \\(", tolower(sub_group1))) %>%
    dplyr::transmute(Trial = citation, Outcome = measure_composite,
                     Measure = measure_cleaned, n_int, n_ctrl,
                     MD = round(as.numeric(md_bg), 3), SE = round(as.numeric(md_se_bg), 3),
                     SMD = round(as.numeric(hedgesg), 3), Analysis = lab)
}
study_level <- dplyr::bind_rows(
  read_trial_rows("data/Meat_Analytic_Dataset.xlsx", "main"),
  read_trial_rows(sens_runs$SA1$dataset, "SA1"),
  read_trial_rows(sens_runs$SA2$dataset, "SA2")
) %>%
  tidyr::pivot_wider(id_cols = c(Trial, Outcome, Measure),
                     names_from = Analysis, values_from = c(n_int, n_ctrl, MD, SE, SMD)) %>%
  dplyr::arrange(Trial, Outcome, Measure)

## 6d. Inputs, for the record ####
inputs_tbl <- magkos_itt %>%
  dplyr::transmute(Scenario = "SA1", Trial = "Magkos 2022",
                   Source = "Supplementary Table 5, ITT with multiple imputation",
                   Group = group_id, Measure = measure_reported,
                   Time = paste(time, "weeks"), n, Value = value, SE = se)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 7. GATHER BOTH SCENARIO RUNS INTO THE ANALYSIS FOLDER ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Stacks every results sheet across scenarios, writes one dataset workbook,
# then removes the staging folder. Runs supplied through itt_pp_supplied_runs (checking only) have no
# staging folder, so this step is skipped for them.
runs_for_combine <- stats::setNames(sens_runs, vapply(sens_runs, `[[`, character(1), "label"))
full_sheets <- if (all(vapply(runs_for_combine, function(r) !is.null(r$run_dir) && dir.exists(r$run_dir), logical(1)))) {
  combine_sensitivity_output(
    runs         = runs_for_combine,
    out_dir      = sens$out_dir,
    dataset_file = "Meat_Analytic_Dataset_ITT_PP_sensitivity.xlsx"
  )
} else {
  message("Supplied runs: full results, datasets, and plots not gathered.")
  list()
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 8. WRITE THE RESULTS WORKBOOK ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

cmp_notes <- tibble::tibble(
  Item = c("Run date", "Main run", "Output folder", "SA1: both ITT", "SA2: previous main",
           "Other trials", "Sheets", "Columns", "Reading_changes", "Shading"),
  Description = c(
    format(Sys.time(), "%Y-%m-%d %H:%M"),
    paste(file.path("output/results", reference_run),
          "(Griffin 2013 and Magkos 2022 both completers)"),
    paste(sens$out_dir, "(datasets: Meat_Analytic_Dataset_ITT_PP_sensitivity.xlsx; no plots, model output only)"),
    paste("Griffin 2013 ITT (Table 2, all participants, last observation carried forward);",
          "Magkos 2022 ITT with multiple imputation (Supplementary Table 5; n = 56, 52).",
          "Scenario label: SA1_bothITT."),
    paste("Griffin 2013 ITT; Magkos 2022 completers. The main analysis before 12 Nov 2026.",
          "Scenario label: SA2_previousMain."),
    "Formica 2020 and Daly 2014 report observed data only; Sayer 2017 reports ITT only. Unchanged in every analysis.",
    "Overall, Protein_subgroup, Study_level, and Inputs compare the scenarios with the main analysis. Full_ sheets hold every results table from both scenario runs, stacked; the Scenario column gives the scenario.",
    "Suffix _main, _SA1, _SA2. Shift = estimate minus the main estimate.",
    "TRUE when the 95% CI excludes zero in the scenario but not in the main analysis, or the reverse.",
    "Shaded cells: 95% CI excludes zero (p < 0.05). A reading aid only; interpret estimate, interval, and exact p together."
  )
)

cmp_path <- file.path(sens$out_dir, "ITT_PP_Sensitivity.xlsx")
write_formatted_workbook(
  c(list(Overall          = cmp_overall,
         Protein_subgroup = cmp_protein,
         Study_level      = study_level,
         Inputs           = inputs_tbl),
    full_sheets),
  path  = cmp_path,
  notes = cmp_notes
)

message("ITT vs. completers sensitivity complete. Comparison: ", normalizePath(cmp_path))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# END OF SCRIPT ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

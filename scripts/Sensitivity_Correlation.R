#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# CORRELATION SENSITIVITY ANALYSIS (r = 0.70, 0.85, 0.95)
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 13 Nov 2026 (one folder; model output only, no plots)
#
# RUN ORDER: after the main analysis. Approved by Jenn Peregoy, 12 Nov 2026.
# Running it changes no main result.
#
# PURPOSE: change-score SDs use an imputed pre-post correlation of r = 0.85.
# This script rebuilds the analytic dataset at r = 0.70 and r = 0.95, reruns
# the full analysis on each, and lines up the overall and protein-matched
# subgroup estimates for all three values. Our PROSPERO record says imputation
# "may be accompanied by a sensitivity analysis to assess the influence of
# imputed values"; this is that analysis.
#
# INPUT:  master database (read by the cleaning script, read-only)
#         reference main run (r = 0.85) in output/results/<reference_run>/
# OUTPUT: one folder per run, output/correlation_sensitivity/<timestamp>/
#         (gitignored, like all of output/). It holds the whole analysis:
#           Correlation_Sensitivity.xlsx: comparison sheets (Overall,
#             Protein_subgroup), then every results sheet for both r values,
#             stacked with a Scenario column (Full_Overall, Full_Subgroup_Influence, ...)
#           Meat_Analytic_Dataset_r_sensitivity.xlsx: rebuilt datasets, one
#             sheet per r (r070, r095)
#         No forest, Baujat, or funnel plots: only the model output is needed
#         (Jenn Peregoy, 13 Nov 2026), so the analysis runs with
#         skip_plots_override = TRUE. This also makes the runs much faster.
#         The two pipeline runs are made in a temporary _staging subfolder,
#         which is removed once everything is gathered.
#         Nothing in data/ or output/results/ is written or changed.
#
# HOW IT WORKS: each script is sourced into its own fresh environment with an
# override variable set only inside that environment (within_r_override for
# the cleaning script; analysis_input_override and run_label_override for the
# analysis script). Nothing is left behind in your global environment, so a
# later click on Source in either script runs the main analysis as usual.
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Expect it to take about twice as long as one full
# analysis run. Commit to the 'internal' branch when you finish.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0. SET WORKING DIRECTORY AND PACKAGES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Project folder. Skipped if it does not exist (for example on another
# computer); then open the .Rproj first so the working directory is right.
project_dir <- "/Users/jenniferperegoy/Library/CloudStorage/OneDrive-SharedLibraries-TraverseScience,Inc/Internal - Documents/Projects/2024-02 Meat SRMA/Database/Meat SRMA"
if (dir.exists(project_dir)) setwd(project_dir)

# Only the packages this driver uses directly; the two sourced scripts load
# their own
library(dplyr)
library(readxl)
library(tibble)

# Formatted Excel writer shared by all scripts
source("scripts/Excel_Output_Helpers.R")
# Gathers the per-r runs into one analysis folder (one workbook, one dataset
# workbook, one set of plot folders)
source("scripts/Sensitivity_Output_Helpers.R")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1. SETTINGS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Correlations to test besides the main value (0.85). These are the ends of
# the observed 0.70 to 0.99 range rounded inward, as in the avocado MA.
r_values <- c(0.70, 0.95)

# Main run (r = 0.85) to compare against: by default the newest folder in
# output/results/ (the same rule Summary Forest Plots.R uses), so the
# comparison uses the same code and data as the paper. To pin a run, replace
# this line with its folder name, for example reference_run <- "20261112-1500".
reference_run <- tail(sort(list.dirs("output/results", recursive = FALSE,
                                     full.names = FALSE)), 1)
message("Comparing against main run: ", reference_run)

# One folder for this whole sensitivity analysis, with a _staging subfolder
# for the two pipeline runs (removed at the end)
sens_root <- "output/correlation_sensitivity"
sens      <- new_sensitivity_folder(sens_root)
message("Output folder: ", sens$out_dir)

# Columns carried into the comparison tables
est_cols <- c("k", "Effect", "CI_Lower", "CI_Upper", "P.random", "I2", "Tau2_betw")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2. HELPER FUNCTIONS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## r_label: 0.70 -> "r070", 0.85 -> "r085", 0.95 -> "r095" ####
r_label <- function(r) sprintf("r%03d", round(r * 100))

## run_one_r: rebuild the dataset at one r, then run the full analysis ####
run_one_r <- function(r) {
  lab <- r_label(r)
  message("==== Correlation sensitivity: r = ", r, " (", lab, ") ====")

  # Step 1: cleaning script in a fresh environment, with r overridden there
  # only. The rebuilt dataset goes to the staging folder.
  env_clean <- new.env()
  assign("within_r_override", r, envir = env_clean)
  assign("analytic_out_path_override",
         file.path(sens$staging, paste0("Meat_Analytic_Dataset_", lab, ".xlsx")),
         envir = env_clean)
  source("scripts/Creation_of_Meat_Analytic_Dataset.R", local = env_clean)
  ds_path <- get("analytic_out_path", envir = env_clean)

  # Guard: the main dataset must never be the output of a sensitivity run
  stopifnot(ds_path != "data/Meat_Analytic_Dataset.xlsx")

  # Guard: every computed change score ("Within2") must carry this r
  ds    <- readxl::read_excel(ds_path, sheet = 1)
  r_obs <- unique(stats::na.omit(ds$correlation[ds$comparison %in% "Within2"]))
  if (!isTRUE(all.equal(r_obs, r))) {
    stop("Rebuilt dataset has r = ", paste(r_obs, collapse = ", "),
         " in Within2 rows; expected ", r, ".")
  }

  # Step 2: analysis script in a fresh environment, reading the rebuilt
  # dataset. Its run folder goes to the staging folder too.
  env_an <- new.env()
  assign("analysis_input_override", ds_path, envir = env_an)
  assign("run_label_override",      lab,     envir = env_an)
  assign("results_root_override",   file.path(sens$staging, "runs"), envir = env_an)
  assign("skip_plots_override",     TRUE,    envir = env_an)   # model output only
  source("scripts/Analysis_Meat_SRMA.R", local = env_an)

  list(
    label     = lab,
    dataset   = ds_path,
    run_dir   = get("output_dir", envir = env_an),
    overall   = get("summary_main_outcomes", envir = env_an),
    subgroups = get("summary_subgroup_outcomes", envir = env_an)
  )
}

## widen: keep estimate columns and add the r label as a suffix ####
widen <- function(df, lab, by) {
  df %>%
    dplyr::select(dplyr::all_of(by), dplyr::any_of(est_cols)) %>%
    dplyr::rename_with(~ paste0(.x, "_", lab), -dplyr::all_of(by))
}

## order_cols: put each statistic side by side for r = 0.70, 0.85, 0.95 ####
order_cols <- function(df, by) {
  side_by_side <- as.vector(t(outer(est_cols, c("r070", "r085", "r095"), paste, sep = "_")))
  df %>% dplyr::select(dplyr::all_of(by), dplyr::any_of(side_by_side), dplyr::everything())
}

## excludes_zero: TRUE when the 95% CI lies entirely above or below zero ####
excludes_zero <- function(lo, hi) !is.na(lo) & !is.na(hi) & (lo > 0 | hi < 0)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 3. RUN r = 0.70 AND r = 0.95 ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

sens_runs <- lapply(r_values, run_one_r)
names(sens_runs) <- vapply(sens_runs, `[[`, character(1), "label")

# setwd() inside the sourced scripts points to the same folder; reset anyway
if (dir.exists(project_dir)) setwd(project_dir)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 4. READ THE MAIN RUN (r = 0.85) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

ref_xlsx <- file.path("output/results", reference_run, "Model output", "All_Results.xlsx")
if (!file.exists(ref_xlsx)) stop("Reference run not found: ", ref_xlsx)

ref_overall   <- readxl::read_excel(ref_xlsx, sheet = "Overall")
ref_subgroups <- readxl::read_excel(ref_xlsx, sheet = "Subgroup_Influence")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 5. BUILD COMPARISON TABLES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 5a. Overall estimates at r = 0.70, 0.85, 0.95 ####
cmp_overall <- widen(ref_overall, "r085", "Outcome")
for (lab in names(sens_runs)) {
  cmp_overall <- cmp_overall %>%
    dplyr::left_join(widen(sens_runs[[lab]]$overall, lab, "Outcome"), by = "Outcome")
}

# Shift in the point estimate relative to r = 0.85, and whether the
# "interval excludes zero" reading changes at either end of the range
cmp_overall <- cmp_overall %>%
  dplyr::mutate(
    Shift_r070 = round(Effect_r070 - Effect_r085, 2),
    Shift_r095 = round(Effect_r095 - Effect_r085, 2),
    Reading_changes =
      excludes_zero(CI_Lower_r070, CI_Upper_r070) != excludes_zero(CI_Lower_r085, CI_Upper_r085) |
      excludes_zero(CI_Lower_r095, CI_Upper_r095) != excludes_zero(CI_Lower_r085, CI_Upper_r085)
  ) %>%
  order_cols("Outcome") %>%
  dplyr::arrange(dplyr::desc(k_r085), Outcome)

## 5b. Protein-matched vs. higher-protein subgroups ####
# The central message rests on this post-hoc split, so it is shown separately
sub_by <- c("Outcome", "Subgroup_Level")
pm_only <- function(df) {
  df %>% dplyr::filter(Subgroup_Var == "protein_matched",
                       is.na(Subgroup_Level) | Subgroup_Level != "All")
}
cmp_protein <- widen(pm_only(ref_subgroups), "r085", sub_by)
for (lab in names(sens_runs)) {
  cmp_protein <- cmp_protein %>%
    dplyr::left_join(widen(pm_only(sens_runs[[lab]]$subgroups), lab, sub_by), by = sub_by)
}
cmp_protein <- cmp_protein %>%
  dplyr::mutate(
    Shift_r070 = round(Effect_r070 - Effect_r085, 2),
    Shift_r095 = round(Effect_r095 - Effect_r085, 2),
    Reading_changes =
      excludes_zero(CI_Lower_r070, CI_Upper_r070) != excludes_zero(CI_Lower_r085, CI_Upper_r085) |
      excludes_zero(CI_Lower_r095, CI_Upper_r095) != excludes_zero(CI_Lower_r085, CI_Upper_r085)
  ) %>%
  order_cols(sub_by) %>%
  dplyr::arrange(Outcome, Subgroup_Level)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 6. GATHER BOTH RUNS INTO THE ANALYSIS FOLDER ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Stacks every results sheet across r, writes one dataset workbook, then
# removes the staging folder
full_sheets <- combine_sensitivity_output(
  runs         = sens_runs,
  out_dir      = sens$out_dir,
  dataset_file = "Meat_Analytic_Dataset_r_sensitivity.xlsx"
)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 7. WRITE THE RESULTS WORKBOOK ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

cmp_notes <- tibble::tibble(
  Item = c("Run date", "Main run (r = 0.85)", "Output folder", "Sheets", "Columns",
           "Reading_changes", "Shading"),
  Description = c(
    format(Sys.time(), "%Y-%m-%d %H:%M"),
    file.path("output/results", reference_run),
    paste(sens$out_dir, "(datasets: Meat_Analytic_Dataset_r_sensitivity.xlsx; no plots, model output only)"),
    "Overall and Protein_subgroup compare r = 0.70, 0.85, 0.95. Full_ sheets hold every results table from the r = 0.70 and r = 0.95 runs, stacked; the Scenario column gives the r.",
    "Suffix _r070, _r085, _r095 = within-subject correlation used for change-score SDs. Shift = estimate minus the r = 0.85 estimate.",
    "TRUE when the 95% CI excludes zero at one r but not at r = 0.85.",
    "Shaded cells: 95% CI excludes zero (p < 0.05). A reading aid only; interpret estimate, interval, and exact p together."
  )
)

cmp_path <- file.path(sens$out_dir, "Correlation_Sensitivity.xlsx")
write_formatted_workbook(
  c(list(Overall          = cmp_overall,
         Protein_subgroup = cmp_protein),
    full_sheets),
  path  = cmp_path,
  notes = cmp_notes
)

message("Correlation sensitivity complete. Comparison: ", normalizePath(cmp_path))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# END OF SCRIPT ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

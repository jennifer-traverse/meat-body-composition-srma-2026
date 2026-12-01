#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# DATA CLEANING AND HARMONIZATION: builds the analytic dataset
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 30 Nov 2026 (thigh CSA cm^2 to mm^2 factor, section 2d)
#
# RUN ORDER: 1 of 2. Run this before Analysis_Meat_SRMA.R.
#
# PURPOSE: reads the extraction database, cleans and standardizes the data,
# calculates within-group change scores and between-group effect sizes
# (MD and SMD via metafor::escalc), and writes the analytic dataset.
#
# INPUT:  ../Meat BW database.xlsx (master database, read-only; never re-saved)
#           Sheet 'Group Data'  : group-level outcome measurements
#           Sheet 'Review Data' : study-level characteristics
#           Sheet 'Comparators' : intervention vs. comparator pairings
#         In the public release the master is not shipped; the script falls
#         back to data/Meat_Extraction_Database.xlsx (section 1).
#         ../Meat_RoB_Reaudit_R1.xlsx : revised RoB 2 ratings (section 1a;
#           internal only; the public extraction database already holds them)
# OUTPUT: data/Meat_Analytic_Dataset.xlsx (generated; never edit by hand)
# USES:   scripts/Excel_Output_Helpers.R (formatted Excel writer)
#         scripts/RoB_Reaudit_Helpers.R (R1 risk of bias re-audit, section 1a)
#
# KEY DECISIONS (each documented where it is applied):
#   - Risk of bias (decided 19 Nov 2026): revised RoB 2 ratings from the R1
#     re-audit replace the master's ratings in memory (section 1a). This sets
#     overall_ro_b, which defines the high risk of bias sensitivity analysis.
#     Magkos 2022 moves from Low to High overall.
#   - Analysis population (decided 12 Nov 2026): completers (observed data)
#     wherever a trial reports both ITT and completers. Griffin 2013 switched
#     from ITT to its 12-month completers in section 1b; Magkos 2022 already
#     completers.
#   - IQR to SD: SD = (Q3 - Q1) / 1.35; median to mean: (Q1 + median + Q3) / 3
#     (Wan X, et al. BMC Med Res Methodol. 2014;14:135)
#   - 95% CI to SD: SD = sqrt(n) x |UL - LL| / 3.92 (Cochrane Handbook, ch. 6)
#   - Within-subject correlation r = 0.85 imputed for SD of change
#     (midpoint of the observed 0.70 to 0.99 range; manuscript Methods).
#     Set once in section 0b (within_r). The correlation sensitivity analysis
#     (r = 0.70 and 0.95) is run by scripts/Sensitivity_Correlation.R and
#     never overwrites data/Meat_Analytic_Dataset.xlsx (added 11 Nov 2026).
#   - Units: lb to kg x (1/2.205); in to cm x 2.54; thigh CSA cm^2 to mm^2 x 100 (2d)
#   - Yamashita 1998 hip circumference SD: delta method (section 3)
#   - Daly, Formica, Griffin, Mitchell: T1 rebuilt from reported % change
#   - Poddar 2013 0-6 month SEs taken from Table 2, the same analysis as its
#     6-12 and 0-12 month rows (section 2c; decided 20 Oct 2026)
#   - Phased trials, time-window rule (decided 20 Oct 2026): the main analysis
#     uses the longest period from randomization during which meat intake
#     differed. This script builds the Benassi-Evans 2009 whole-trial row
#     (0-52 wks, section 5d-2), drops the Magkos 2022 full-study row (only its
#     maintenance phase varied meat), and sets window-specific durations
#     (section 18). Poddar 2013 reports its 0-12 month change directly.
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Commit to the 'internal' branch when you finish.
# Section headers appear in the outline (Cmd+Shift+O). Dividers use #~#~ so
# they do not create 'Untitled' outline entries.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0. SET WORKING DIRECTORY ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Project folder on Jenn's computer. Skipped if it does not exist (for example
# in a public clone); then open the .Rproj or set the working directory to the
# repository root yourself. (Changed for release v1.1.0, 1 Dec 2026.)
project_dir <- "/Users/jenniferperegoy/Library/CloudStorage/OneDrive-SharedLibraries-TraverseScience,Inc/Internal - Documents/Projects/2024-02 Meat SRMA/Database/Meat SRMA"
if (dir.exists(project_dir)) setwd(project_dir)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0. PACKAGES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

Install_And_Load <- function(packages) {
  not_installed <- packages[!(packages %in% installed.packages()[, "Package"])]
  if (length(not_installed)) {
    install.packages(not_installed, repos = "https://cran.rstudio.com/")
  }
  for (pkg in packages) {
    library(pkg, character.only = TRUE, quietly = TRUE)
  }
}

Install_And_Load(c(
  "tidyverse", "ggplot2", "readxl", "ggpubr", "gmodels", "grid", "gtable",
  "vcd", "cowplot", "ggExtra", "viridis", "stringr", "meta", "metafor",
  "pwr", "writexl", "dplyr", "furniture", "data.table", "psych", "skimr",
  "gtsummary", "kableExtra", "magick", "webshot2", "corrplot", "Hmisc",
  "purrr", "knitr", "flextable", "janitor", "openxlsx"
))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0b. ANALYSIS SETTINGS: WITHIN-SUBJECT CORRELATION ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# within_r is the pre-post correlation used to compute the SD of change for
# every change score built from baseline and follow-up values (section 6 sets
# it on each row; the escalc() calls in section 9 use it). The main analysis
# uses r = 0.85, the midpoint of the observed 0.70 to 0.99 range (manuscript
# Methods).
#
# Correlation sensitivity analysis (added 11 Nov 2026): when
# scripts/Sensitivity_Correlation.R runs this script, it sets
# within_r_override to 0.70 or 0.95. The rebuilt dataset is then written to
# output/correlation_sensitivity/, so the main analytic dataset in data/ is
# never overwritten. When you click Source yourself, no override exists and
# r = 0.85 is used.

within_r <- if (exists("within_r_override", inherits = TRUE)) within_r_override else 0.85

# Stop early unless within_r is a single correlation strictly between 0 and 1
stopifnot(is.numeric(within_r), length(within_r) == 1, within_r > 0, within_r < 1)

# Main run writes to data/; a sensitivity run writes to output/ with r in the
# file name (for example Meat_Analytic_Dataset_r070.xlsx for r = 0.70).
# Other sensitivity drivers (for example scripts/Sensitivity_ITT_PP.R) set
# analytic_out_path_override so their datasets also stay out of data/.
is_main_r <- isTRUE(all.equal(within_r, 0.85))
analytic_out_path <- if (exists("analytic_out_path_override", inherits = TRUE)) {
  analytic_out_path_override
} else if (is_main_r) {
  "data/Meat_Analytic_Dataset.xlsx"
} else {
  file.path("output/correlation_sensitivity",
            sprintf("Meat_Analytic_Dataset_r%03d.xlsx", round(within_r * 100)))
}

# Guard: only the plain main run may write the main analytic dataset
if (analytic_out_path == "data/Meat_Analytic_Dataset.xlsx" &&
    (exists("group_data_override_fn", inherits = TRUE) ||
     exists("griffin_population_override", inherits = TRUE))) {
  stop("A sensitivity override is set, so this run must not write data/Meat_Analytic_Dataset.xlsx.")
}

# Say clearly in the console when this is not the main run
if (!is_main_r) {
  message("SENSITIVITY RUN: within-subject correlation r = ", within_r,
          ". Writing to ", analytic_out_path, "; the main dataset is untouched.")
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1. READ DATA ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Which database to read:
#   - Internal (Traverse) copy: the master database one folder up. It is the single
#     original. Read-only: never re-save it from R (openxlsx corrupts it).
#   - Public release (GitHub/Zenodo): the master is not shipped, so fall back to the
#     public export in data/, which is generated from the master at each release.
db_path <- if (file.exists("../Meat BW database.xlsx")) {
  "../Meat BW database.xlsx"
} else {
  "data/Meat_Extraction_Database.xlsx"
}

data_outcomes <- read_excel(
  db_path,
  sheet     = "Group Data",
  col_names = TRUE
)
data_review <- read_excel(
  db_path,
  sheet     = "Review Data",
  col_names = TRUE
)
data_comp <- read_excel(
  db_path,
  sheet     = "Comparators",
  col_names = TRUE
)

## 1c. Percent women per publication, for the sex subgroup ####
# Added 1 Dec 2026 (decided by Jenn): the sex subgroup uses the same grouping as
# Figure 2B (Tableau field "Sex", built from "% Women"): less than 40% women =
# mostly male; 40% to 60% = balanced; more than 60% = mostly female; no data =
# not reported. Percent women is read from the Group Data rows whose
# "Measure, Cleaned" is "Female" and averaged across the publication's groups
# (for example Magkos 2022: 62% and 54%, mean 58%, balanced). The master is
# only read here, never changed. Murphy 2012 has no such rows (not reported).
sex_raw <- data_outcomes
names(sex_raw) <- janitor::make_clean_names(names(sex_raw))
pct_women_tbl <- sex_raw %>%
  dplyr::filter(tolower(trimws(measure_cleaned)) == "female") %>%
  dplyr::mutate(value_converted = suppressWarnings(as.numeric(value_converted))) %>%
  dplyr::group_by(citation) %>%
  dplyr::summarize(pct_women = mean(value_converted, na.rm = TRUE), .groups = "drop")
rm(sex_raw)

## 1a. Risk of bias re-audit (R1, Reviewer 1 comment R1.4) ####
# Added 19 Nov 2026. The re-audit revised Domain 1 for the publications
# originally rated Low in that domain, and Domains 2 and 3 for Magkos 2022
# (single rater, JAP). The helper writes the revised ratings into the Review
# Data columns in memory and recomputes the overall rating for re-audited
# trials; it prints every rating that changed. The master is never changed.
# Must run before clean_names(), because the helper uses the raw column names.
source("scripts/RoB_Reaudit_Helpers.R")
data_review <- apply_rob_reaudit(data_review, find_rob_reaudit_file())

# Standardize column names to lower snake_case across all three sheets
data_outcomes <- data_outcomes %>% clean_names()
data_comp     <- data_comp     %>% clean_names()
data_review   <- data_review   %>% clean_names()

# Keep only primary comparisons in the Comparators sheet
data_comp <- data_comp %>% filter(primary_comparison == "Y")

# Sensitivity hook (added 12 Nov 2026): a sensitivity driver can swap Group
# Data values in memory before any cleaning, for example
# scripts/Sensitivity_ITT_PP.R, which replaces per-protocol values with ITT
# values or the reverse. The master database itself is never changed. When you
# click Source yourself, no override exists and nothing happens here.
if (exists("group_data_override_fn", inherits = TRUE)) {
  data_outcomes <- group_data_override_fn(data_outcomes)
  message("SENSITIVITY RUN: Group Data values replaced by group_data_override_fn().")
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1b. ANALYSIS POPULATION: GRIFFIN 2013 COMPLETERS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Decision (Jenn Peregoy and Stephen Fleming, 12 Nov 2026; Reviewer 1, R1.3):
# when a trial reports both an intention-to-treat (ITT) and a completers
# analysis, the main analysis uses observed (available-case) outcome data,
# that is, completers. This matches what 11 of the 13 trials contribute.
# Imputation-based results are used only where a trial reports nothing else
# (Sayer 2017, baseline carried forward). Rule set during revision, after
# review of each trial's reported analyses.
#
# Only Griffin 2013 and Magkos 2022 report both. Magkos 2022 is already
# entered as completers (Table 3, "PP") in the database. Griffin 2013 is
# entered as ITT ("All participants", last observation carried forward), so
# its 0-12 month change rows are replaced here by the 12-month completers from
# the same table. The master database is not changed.
#
# Source: Griffin HJ, et al. Diabetes Obes Metab. 2013;15:572-5, Table 2,
# "12 month completers": HP n = 21, HC n = 15. The table reports the LOSS from
# baseline as mean (95% CI); the database stores changes, so each value and CI
# limit is negated, as in the existing rows.
# Assumption: completers' baseline values are not reported, so the
# all-participant baseline rows (n = 36, 35) are kept as T0.
#
# The ITT/PP sensitivity driver (scripts/Sensitivity_ITT_PP.R) sets
# griffin_population_override = "ITT" to keep the original ITT rows. When you
# click Source yourself, the completers are used.

griffin_population <- if (exists("griffin_population_override", inherits = TRUE)) {
  griffin_population_override
} else {
  "completers"
}
stopifnot(griffin_population %in% c("completers", "ITT"))

# 12-month completer values from Table 2 (loss from baseline, with 95% CI)
griffin_completers <- tibble::tribble(
  ~group_id, ~measure_reported,        ~n, ~loss, ~ci_lo, ~ci_hi,
  "HP diet", "Body weight",            21,   9.6,    3.8,   15.4,
  "HC diet", "Body weight",            15,   4.1,    0.7,    7.6,
  "HP diet", "Loss of initial weight", 21,   9.8,    3.9,   15.7,
  "HC diet", "Loss of initial weight", 15,   4.6,    0.6,    8.5,
  "HP diet", "Waist circumference",    21,   7.9,    3.8,   12.0,
  "HC diet", "Waist circumference",    15,   2.4,    0.3,    4.5,
  "HP diet", "Lean mass",              21,   0.9,   -0.2,    2.1,
  "HC diet", "Lean mass",              15,   0.3,   -0.6,    1.1,
  "HP diet", "Loss of initial fat",    21,  16.4,    5.5,   27.3,
  "HC diet", "Loss of initial fat",    15,  10.3,    2.8,   17.8,
  "HP diet", "Fat mass",               21,   8.3,    3.1,   13.4,
  "HC diet", "Fat mass",               15,   4.2,    1.1,    7.3,
  "HP diet", "Total body fat",         21,   4.9,    1.4,    8.4,
  "HC diet", "Total body fat",         15,   2.8,    0.4,    5.1,
  "HP diet", "Abdominal fat",          21,   5.8,    1.8,    9.8,
  "HC diet", "Abdominal fat",          15,   3.0,   -0.1,    6.0
)

if (griffin_population == "completers") {
  # Group Data value columns are read as text, so new values are written as
  # text (units are unchanged, so converted columns get the same values)
  as_txt <- function(x) format(x, digits = 15, trim = TRUE)
  for (j in seq_len(nrow(griffin_completers))) {
    r <- griffin_completers[j, ]
    i <- which(data_outcomes$citation == "Griffin 2013" &
                 data_outcomes$comparison == "Within" &
                 data_outcomes$sub_group1 == "All participants" &
                 suppressWarnings(as.numeric(data_outcomes$time)) == 12 &
                 data_outcomes$group_id == r$group_id &
                 data_outcomes$measure_reported == r$measure_reported)
    # Stop if the database layout changed and a row is no longer found once
    if (length(i) != 1) stop("Griffin 2013 row not matched exactly once: ",
                             r$group_id, " / ", r$measure_reported)
    data_outcomes$n[i] <- r$n
    data_outcomes$value[i]           <- as_txt(-r$loss)
    data_outcomes$value_converted[i] <- as_txt(-r$loss)
    data_outcomes$lower[i]           <- as_txt(-r$ci_lo)
    data_outcomes$lower_converted[i] <- as_txt(-r$ci_lo)
    data_outcomes$upper[i]           <- as_txt(-r$ci_hi)
    data_outcomes$upper_converted[i] <- as_txt(-r$ci_hi)
  }
  message("Griffin 2013: 12-month completers used (", nrow(griffin_completers),
          " change rows replaced).")
} else {
  message("Griffin 2013: ITT rows used (sensitivity run).")
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2. INITIAL CLEANING OF GROUP DATA ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 2a. Remove rows that cause downstream merging problems ####
# Haub 2002:    time == -3 is a pre-run-in timepoint, not a valid baseline
# Murphy 2014:  % lean mass rows are duplicates in a different unit
# Mitchell 2021: Tables 1 and 4 contain carryover measures, not primary outcomes
# Griffin 2013: "Loss of initial..." rows are redundant % change presentations;
#               subject characteristics rows are not outcomes

data_outcomes <- data_outcomes %>%
  filter(
    !(citation == "Haub 2002"     & time == -3),
    !(citation == "Murphy 2014"   & measure_reported == "% Lean mass"),
    !(citation == "Mitchell 2021" & source %in% c("Table 1", "Table 4")),
    !(citation == "Griffin 2013"  & measure_reported %in%
        c("Loss of initial fat", "Loss of initial weight")),
    !(citation == "Griffin 2013"  & measure_domain == "Subject characteristics")
  )


## 2b. Force numeric types ####

# Group-level outcome variables
outcome_num_cols <- c(
  "time", "n", "value", "se", "sd", "lower", "upper",
  "value_converted", "se_converted", "sd_converted",
  "lower_converted", "upper_converted"
)
data_outcomes[, outcome_num_cols] <- lapply(data_outcomes[, outcome_num_cols],
                                            as.numeric)

# Study-level dietary intake and design variables
review_num_cols <- c(
  "sample_size_randomized", "max_intervention_length_days",
  "intervention_duration_weeks", "mean_baseline_bmi",
  "trt_protein_intake_percent_e", "comp_protein_intake_percent_e",
  "trt_protein_intake_g_d",       "comp_protein_intake_g_d",
  "trt_protein_intake_g_kg_d",    "comp_protein_intake_g_kg_d",
  "trt_carb_intake_percent_e",    "comp_carb_intake_percent_e",
  "trt_carb_intake_g_d",          "comp_carb_intake_g_d",
  "trt_fat_intake_percent_e",     "comp_fat_intake_percent_e",
  "trt_fat_intake_g_d",           "comp_fat_intake_g_d",
  "trt_fiber_intake_g_d",         "comp_fiber_intake_g_d",
  "trt_tei_kcal_d",               "comp_tei_kcal_d",
  "tei_diff_kcal", "protein_difference_percent_e", "protein_difference_g_d",
  "trt_sum_percent_e", "comp_sum_percent_e"
)
data_review[, review_num_cols] <- lapply(data_review[, review_num_cols],
                                         as.numeric)


## 2c. Poddar 2013 weight-loss phase: use Table 2 standard errors ####
# What: replace the 0-6 month SEs (and the SDs derived from them) for weight,
#       waist, and body fat % with the values from the paper's Table 2.
# Why:  these rows were extracted from Table 1 (paired t tests within each arm),
#       but BMI and every 6-12 and 0-12 month row come from Table 2 (MANOVA
#       comparing the arms). The main analysis uses Poddar's 0-12 month rows,
#       which exist only in Table 2. Using Table 2 for the 0-6 month rows too means
#       the weight-loss-phase sensitivity analysis changes ONLY the time window,
#       not the variance source. Table 2 SEs also reproduce the paper's reported
#       between-group p values. Point estimates are identical in both tables.
# Decision: Jenn Peregoy, 20 Oct 2026.
# Source: Poddar KH, et al. Appetite. 2013;71:379-387, Table 2.
# Conversions match the database: lb to kg x (1/2.205); in to cm x 2.54.
poddar_t2_se <- tibble::tribble(
  ~group_id,       ~measure_cleaned,      ~se_t2, ~to_metric,
  "Meat diet",     "Body weight",         3.11,   1 / 2.205,
  "Mushroom diet", "Body weight",         3.15,   1 / 2.205,
  "Meat diet",     "Waist circumference", 0.36,   2.54,
  "Mushroom diet", "Waist circumference", 0.37,   2.54,
  "Meat diet",     "Body fat",            0.99,   1,
  "Mushroom diet", "Body fat",            1.01,   1,      # same in both tables
  "Meat diet",     "BMI",                 0.76,   1,      # already Table 2
  "Mushroom diet", "BMI",                 0.77,   1       # already Table 2
) %>%
  dplyr::mutate(citation = "Poddar 2013", sub_group1 = "Weight loss (0-6 mos)")

# Join on study, phase, arm, and outcome so no other study can match
data_outcomes <- data_outcomes %>%
  dplyr::left_join(poddar_t2_se,
                   by = c("citation", "sub_group1", "group_id", "measure_cleaned")) %>%
  dplyr::mutate(
    fix_t2          = !is.na(se_t2),
    # SD = SE x sqrt(n); lower/upper = value -/+ SD, as the database rows were entered
    se              = dplyr::if_else(fix_t2, se_t2, se),
    sd              = dplyr::if_else(fix_t2, se_t2 * sqrt(n), sd),
    lower           = dplyr::if_else(fix_t2, value - sd, lower),
    upper           = dplyr::if_else(fix_t2, value + sd, upper),
    se_converted    = dplyr::if_else(fix_t2, se_t2 * to_metric, se_converted),
    sd_converted    = dplyr::if_else(fix_t2, se_t2 * to_metric * sqrt(n), sd_converted),
    lower_converted = dplyr::if_else(fix_t2, value_converted - sd_converted, lower_converted),
    upper_converted = dplyr::if_else(fix_t2, value_converted + sd_converted, upper_converted)
  )

# Check: exactly 8 rows should have been updated (4 outcomes x 2 arms)
stopifnot(sum(data_outcomes$fix_t2) == 8)
data_outcomes <- data_outcomes %>% dplyr::select(-se_t2, -to_metric, -fix_t2)


## 2d. Thigh muscle CSA: correct the cm^2 to mm^2 conversion factor ####
# What: recompute the converted columns of thigh muscle cross-sectional area
#       rows reported in cm^2, using a factor of 100 (1 cm^2 = 100 mm^2).
# Why:  the master's Conversions sheet uses a factor of 10 for these rows, so
#       their converted values are 10 times too small. The master is read only,
#       so the correction is made here. Supplementary Table 4 lists the
#       correct factor (100).
# Effect: none on the analysis. The pooled thigh CSA outcome uses the percent
#       change each trial reported (section 13). The cm^2 rows (Formica 2020
#       baseline; Haub 2002 baseline and week 12) do not enter the analytic
#       dataset. The fix keeps the converted columns correct for reuse.
# Decision: Jenn Peregoy, 30 Nov 2026.

# Flag the affected rows: thigh CSA reported in cm^2 (absolute or change)
csa_cm2 <- data_outcomes$measure_cleaned == "Thigh muscle cross-sectional area" &
  data_outcomes$unit %in% c("cm^2", "cm^2, change-in")
csa_cm2[is.na(csa_cm2)] <- FALSE

# Check: the master holds at most 6 such rows (Formica 2020 x 2, Haub 2002 x 4)
message("Thigh CSA rows converted from cm^2 to mm^2 (x 100): ", sum(csa_cm2))
stopifnot(sum(csa_cm2) <= 6)

# Recompute each converted column from its reported column (x 100)
for (col in c("value", "se", "sd", "lower", "upper")) {
  data_outcomes[[paste0(col, "_converted")]][csa_cm2] <-
    data_outcomes[[col]][csa_cm2] * 100
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 3. IMPUTE YAMASHITA 1998 HIP CIRCUMFERENCE SD ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Yamashita 1998 did not report hip circumference SD directly; it was derived
# from the reported waist circumference and waist-to-hip ratio values using a
# first-order Taylor series expansion (delta method):
#
#   SD_hip = sqrt( SD_wc^2 / WHR^2  +  WC^2 * SD_whr^2 / WHR^4 )
#
# where WC = waist circumference, WHR = waist-to-hip ratio.

id_cols <- c("index", "citation", "group_id", "time")

hip_sd_yamashita <- data_outcomes %>%
  filter(
    citation      == "Yamashita 1998",
    measure_cleaned %in% c("Waist circumference", "Waist-hip ratio")
  ) %>%
  dplyr::select(all_of(id_cols), measure_cleaned, value, sd,
                value_converted, sd_converted) %>%
  pivot_wider(
    names_from  = measure_cleaned,
    values_from = c(value, sd, value_converted, sd_converted),
    names_glue  = "{measure_cleaned}_{.value}"
  ) %>%
  mutate(across(c(contains("_value"), contains("_sd")), as.numeric)) %>%
  mutate(
    sd_hip_calc = sqrt(
      (`Waist circumference_sd`^2) / (`Waist-hip ratio_value`^2) +
        (`Waist circumference_value`^2 * `Waist-hip ratio_sd`^2) /
        (`Waist-hip ratio_value`^4)
    ),
    sd_hip_calc_converted = sqrt(
      (`Waist circumference_sd_converted`^2) /
        (`Waist-hip ratio_value_converted`^2) +
        (`Waist circumference_value_converted`^2 *
           `Waist-hip ratio_sd_converted`^2) /
        (`Waist-hip ratio_value_converted`^4)
    )
  ) %>%
  dplyr::select(all_of(id_cols), sd_hip_calc, sd_hip_calc_converted)

# Merge the imputed SDs back and replace the placeholder zeros
data_outcomes <- data_outcomes %>%
  left_join(hip_sd_yamashita, by = id_cols) %>%
  mutate(
    sd = if_else(
      citation == "Yamashita 1998" & measure_cleaned == "Hip circumference" & sd == 0,
      sd_hip_calc, sd
    ),
    sd_converted = if_else(
      citation == "Yamashita 1998" & measure_cleaned == "Hip circumference" & sd_converted == 0,
      sd_hip_calc_converted, sd_converted
    )
  ) %>%
  dplyr::select(-sd_hip_calc, -sd_hip_calc_converted)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 4. VARIANCE CONVERSIONS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 4a. IQR → SD ####
# Formula: SD = (Q3 - Q1) / 1.35  (Wan et al. 2014)
# SE is then recalculated as SD / sqrt(n)

data_outcomes <- data_outcomes %>%
  mutate(
    sd = case_when(range_type == "IQR" ~ (upper - lower) / 1.35, TRUE ~ sd),
    se = case_when(range_type == "IQR" ~ sd / sqrt(n),           TRUE ~ se),
    sd_converted = case_when(
      range_type == "IQR" ~ (upper_converted - lower_converted) / 1.35,
      TRUE ~ sd_converted
    ),
    se_converted = case_when(
      range_type == "IQR" ~ sd_converted / sqrt(n),
      TRUE ~ se_converted
    )
  )

## 4b. Median → mean ####
# Formula: mean ≈ (Q1 + median + Q3) / 3  (Luo et al. 2018)

data_outcomes <- data_outcomes %>%
  mutate(
    value = case_when(
      statistic == "Median" ~ (upper + lower + value) / 3,
      TRUE ~ value
    ),
    value_converted = case_when(
      statistic == "Median" ~ (upper_converted + lower_converted + value_converted) / 3,
      TRUE ~ value_converted
    )
  )

# Update labels to reflect the transformations
data_outcomes$statistic[data_outcomes$statistic == "Median"]  <- "Mean transformed (Median)"
data_outcomes$range_type[data_outcomes$range_type == "IQR"]   <- "SD transformed (IQR)"

## 4c. 95% CI → SD ####
# Formula: SD = sqrt(n) * |UL - LL| / 3.92  (Higgins et al. 2023 Cochrane Handbook)

data_outcomes <- data_outcomes %>%
  mutate(
    sd = case_when(
      range_type == "95% CI" ~ sqrt(n) * abs(upper - lower) / 3.92,
      TRUE ~ sd
    ),
    se = case_when(range_type == "95% CI" ~ sd / sqrt(n), TRUE ~ se),
    sd_converted = case_when(
      range_type == "95% CI" ~ sqrt(n) * abs(upper_converted - lower_converted) / 3.92,
      TRUE ~ sd_converted
    ),
    se_converted = case_when(
      range_type == "95% CI" ~ sd_converted / sqrt(n),
      TRUE ~ se_converted
    )
  )

data_outcomes$range_type[data_outcomes$range_type == "95% CI"] <- "SD transformed (95% CI)"

## 4d. Fill any remaining missing SEs from SD / sqrt(n) ####

data_outcomes <- data_outcomes %>%
  mutate(
    sd_clean = suppressWarnings(as.numeric(gsub(",", "", sd))),
    n_clean  = suppressWarnings(as.numeric(gsub(",", "", n))),
    se = case_when(
      !is.na(se)                                           ~ se,
      is.na(se) & !is.na(sd_clean) & !is.na(n_clean) &
        n_clean > 0                                        ~ sd_clean / sqrt(n_clean),
      TRUE ~ NA_real_
    ),
    sd_conv_clean = suppressWarnings(as.numeric(gsub(",", "", sd_converted))),
    se_converted = case_when(
      !is.na(se_converted)                                              ~ se_converted,
      is.na(se_converted) & !is.na(sd_conv_clean) & !is.na(n_clean) &
        n_clean > 0                                                     ~ sd_conv_clean / sqrt(n_clean),
      TRUE ~ NA_real_
    )
  ) %>%
  dplyr::select(-sd_clean, -n_clean, -sd_conv_clean)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 5. RESHAPE TO WIDE FORMAT (BASELINE + FOLLOW-UP ON SAME ROW) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Studies with multiple follow-up timepoints: keep BOTH the midpoint and the
# endpoint so that each phase can contribute a separate row to the analysis.
keep_all_times <- c("Magkos 2022", "Benassi-Evans 2009")

# Remove the secondary index column; not needed downstream
data_outcomes <- data_outcomes %>% dplyr::select(-s_index)

# Keys that define a unique study/subgroup/outcome combination
by_keys <- c(
  "citation", "index", "group_id", "sub_group1", "primary_report",
  "study_type", "study_design", "analytical_population",
  "measure_cleaned", "measure_binned", "adjustments", "comparison",
  "measure_domain", "measure_subdomain", "correlation"
)

## 5a. Baseline row (T0): earliest timepoint per group/outcome ####
min_by_group <- data_outcomes %>%
  filter(comparison == "Summary", measure_domain == "Outcome") %>%
  group_by(across(all_of(by_keys))) %>%
  slice_min(time, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  rename(
    value_t0 = value, se_t0 = se, sd_t0 = sd, unit_t0 = unit,
    lower_t0 = lower, upper_t0 = upper, range_type_t0 = range_type,
    n_t0 = n, statistic_t0 = statistic, time_t0 = time,
    time_unit_t0 = time_unit,
    value_converted_t0 = value_converted, se_converted_t0 = se_converted,
    sd_converted_t0 = sd_converted, unit_converted_t0 = unit_converted,
    lower_converted_t0 = lower_converted, upper_converted_t0 = upper_converted
  )

## 5b. Follow-up row (T1) ####
# Regular studies: keep the endpoint (maximum time) only.
# Phased studies (Magkos 2022, Benassi-Evans 2009): keep the FIRST
# non-baseline timepoint as T1; the endpoint is handled separately as T2.

followups_regular <- data_outcomes %>%
  filter(comparison == "Summary", measure_domain == "Outcome",
         !citation %in% keep_all_times) %>%
  group_by(across(all_of(by_keys))) %>%
  slice_max(time, n = 1, with_ties = FALSE) %>%
  ungroup()

followups_special_first <- data_outcomes %>%
  filter(comparison == "Summary", measure_domain == "Outcome",
         citation %in% keep_all_times, time > 0) %>%
  group_by(across(all_of(by_keys))) %>%
  slice_min(time, n = 1, with_ties = FALSE) %>%
  ungroup()

followups_t1 <- bind_rows(followups_regular, followups_special_first) %>%
  rename(
    value_t1 = value, se_t1 = se, sd_t1 = sd, unit_t1 = unit,
    lower_t1 = lower, upper_t1 = upper, range_type_t1 = range_type,
    n_t1 = n, statistic_t1 = statistic, time_t1 = time,
    time_unit_t1 = time_unit,
    value_converted_t1 = value_converted, se_converted_t1 = se_converted,
    sd_converted_t1 = sd_converted, unit_converted_t1 = unit_converted,
    lower_converted_t1 = lower_converted, upper_converted_t1 = upper_converted
  ) %>%
  filter(time_t1 != 0)

## 5c. Join T0 and T1 (baseline to first follow-up) ####
data_change_baseline <- min_by_group %>%
  left_join(followups_t1, by = c(by_keys, "unit_t0" = "unit_t1"),
            multiple = "all") %>%
  distinct() %>%
  filter(!is.na(time_t1))

## 5d. Phased trials: midpoint (T1) to endpoint (T2) ####
special_all <- data_outcomes %>%
  filter(comparison == "Summary", measure_domain == "Outcome",
         citation %in% keep_all_times, time > 0)

# Endpoint: maximum post-baseline time
special_end <- special_all %>%
  group_by(across(all_of(by_keys))) %>%
  slice_max(time, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  rename(
    value_t1 = value, se_t1 = se, sd_t1 = sd, unit_t1 = unit,
    lower_t1 = lower, upper_t1 = upper, range_type_t1 = range_type,
    n_t1 = n, statistic_t1 = statistic, time_t1 = time,
    time_unit_t1 = time_unit,
    value_converted_t1 = value_converted, se_converted_t1 = se_converted,
    sd_converted_t1 = sd_converted, unit_converted_t1 = unit_converted,
    lower_converted_t1 = lower_converted, upper_converted_t1 = upper_converted
  )

# Midpoint: earliest post-baseline time (used as T0 for the second phase)
special_mid <- special_all %>%
  group_by(across(all_of(by_keys))) %>%
  slice_min(time, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  rename(
    value_t0 = value, se_t0 = se, sd_t0 = sd, unit_t0 = unit,
    lower_t0 = lower, upper_t0 = upper, range_type_t0 = range_type,
    n_t0 = n, statistic_t0 = statistic, time_t0 = time,
    time_unit_t0 = time_unit,
    value_converted_t0 = value_converted, se_converted_t0 = se_converted,
    sd_converted_t0 = sd_converted, unit_converted_t0 = unit_converted,
    lower_converted_t0 = lower_converted, upper_converted_t0 = upper_converted
  )

data_change_mid_to_end <- special_mid %>%
  left_join(special_end, by = c(by_keys, "unit_t0" = "unit_t1"),
            multiple = "all") %>%
  filter(!is.na(time_t1))

## 5d-2. Benassi-Evans 2009: baseline (T0) to endpoint (T2), whole trial ####
# Time-window rule (decided by Jenn Peregoy, 20 Oct 2026): for phased trials,
# the main analysis uses the longest period, measured from randomization, during
# which meat intake differed between arms. The weight-loss phase is a sensitivity
# analysis.
#   - Benassi-Evans 2009: the diets continued from week 12 to week 52 and protein
#     intake still differed at week 52 (Table IV: 124.3 vs 91.6 g/day, P < 0.001),
#     so the whole-trial change (weeks 0-52) is the main comparison.
#     Source: Benassi-Evans B, et al. Mutagenesis. 2009;24:271-277.
#   - Magkos 2022 is NOT included here: meat intake varied only in its
#     weight-maintenance phase, so that phase alone is its whole comparison.
#   - Poddar 2013 reports its 0-12 month change directly (Group Data rows), so it
#     needs no reconstruction here.
data_change_full <- min_by_group %>%
  filter(citation == "Benassi-Evans 2009") %>%
  left_join(special_end %>% filter(citation == "Benassi-Evans 2009"),
            by = c(by_keys, "unit_t0" = "unit_t1"), multiple = "all") %>%
  filter(!is.na(time_t1))

## 5e. Combine and label phases ####
data_change_all <- bind_rows(data_change_baseline, data_change_mid_to_end,
                             data_change_full) %>%
  distinct() %>%
  rename(measure_reported = measure_reported.x) %>%
  dplyr::select(-measure_reported.y)

# Label weight-loss and weight-maintenance phases for phased trials
data_change_all <- data_change_all %>%
  mutate(sub_group1 = case_when(
    citation %in% keep_all_times & time_t0 == 0 ~ "Weight loss (T0-T1)",
    citation %in% keep_all_times & time_t0 > 0  ~ "Weight maintenance (T1-T2)",
    TRUE ~ sub_group1
  ))

# Drop the Magkos 2022 full-study row (T0=0 to T2=endpoint): only its
# weight-maintenance phase varied meat intake. Benassi-Evans 2009 keeps its
# full-study row (0-52 wks) as the main comparison; see section 5d-2.
data_change_all <- data_change_all %>%
  filter(
    !(citation == "Magkos 2022"        & time_t0 == 0  & time_t1 == 21)
  )

# Write specific phase labels
data_change_all <- data_change_all %>%
  mutate(sub_group1 = case_when(
    citation == "Magkos 2022"        & time_t0 == 0  & time_t1 == 8  ~
      "Weight loss (0-8 wks)",
    citation == "Magkos 2022"        & time_t0 == 8  & time_t1 == 21 ~
      "Weight maintenance (8-21 wks)",
    citation == "Benassi-Evans 2009" & time_t0 == 0  & time_t1 == 12 ~
      "Weight loss (0-12 wks)",
    citation == "Benassi-Evans 2009" & time_t0 == 12 & time_t1 == 52 ~
      "Weight maintenance (12-52 wks)",
    # Label matches Poddar's full-study row so the analysis script can select
    # both with one rule: grepl("loss \\+ maintenance", ...)
    citation == "Benassi-Evans 2009" & time_t0 == 0  & time_t1 == 52 ~
      "Weight loss + maintenance (0-52 wks)",
    TRUE ~ sub_group1
  ))

# Haub 2002 thigh muscle CSA: use the author-reported within-group change
# value (comparison == "Within") rather than the reconstructed T0→T1 value
data_change_all <- data_change_all %>%
  filter(!(citation == "Haub 2002" &
             measure_cleaned == "Thigh muscle cross-sectional area"))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 6. RECONSTRUCT ABSOLUTE T1 VALUES FOR STUDIES REPORTING % CHANGE ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Daly 2014, Formica 2020, Griffin 2013, and Mitchell 2021 reported within-group
# % changes (or absolute changes from baseline) rather than follow-up means.
# We reconstruct follow-up absolute values so that escalc() can compute MDs.
#
# For absolute change:   T1 = T0 + change
# For % change:          T1 = T0 * (1 + change / 100)
# SDs are scaled accordingly.

data_daly_min <- min_by_group %>%
  filter(
    citation %in% c("Daly 2014", "Formica 2020", "Griffin 2013", "Mitchell 2021"),
    measure_domain == "Outcome",
    !measure_subdomain %in% c("Muscles", "Bones")
  )

data_daly_max <- data_outcomes %>%
  filter(
    measure_domain == "Outcome",
    comparison     == "Within",
    !measure_subdomain %in% c("Muscles", "Bones"),
    (citation == "Daly 2014"     & time == 4)  |
      (citation == "Griffin 2013"  & time == 12) |
      (citation == "Mitchell 2021" & time == 12) |
      (citation == "Formica 2020"  & time == 24)
  ) %>%
  rename(
    value_t1 = value, se_t1 = se, sd_t1 = sd, unit_t1 = unit,
    lower_t1 = lower, upper_t1 = upper, range_type_t1 = range_type,
    n_t1 = n, statistic_t1 = statistic, time_t1 = time,
    time_unit_t1 = time_unit,
    value_converted_t1 = value_converted, se_converted_t1 = se_converted,
    sd_converted_t1 = sd_converted, unit_converted_t1 = unit_converted,
    lower_converted_t1 = lower_converted, upper_converted_t1 = upper_converted
  )

data_daly_change <- data_daly_min %>%
  left_join(data_daly_max,
            by = c("index", "citation", "group_id", "analytical_population",
                   "measure_cleaned", "sub_group1"),
            multiple = "all") %>%
  distinct() %>%
  dplyr::select(-any_of(c(
    "primary_report.y", "study_type.y", "study_design.y", "comparison.y",
    "measure_domain.y", "measure_subdomain.y", "measure_binned.y",
    "measure_reported.y", "correlation.y", "adjustments.y", "source.y"
  ))) %>%
  rename(
    study_type      = study_type.x,
    source          = source.x,
    adjustments     = adjustments.x,
    study_design    = study_design.x,
    comparison      = comparison.x,
    correlation     = correlation.x,
    measure_domain  = measure_domain.x,
    measure_subdomain = measure_subdomain.x,
    measure_binned  = measure_binned.x,
    measure_reported = measure_reported.x,
    primary_report  = primary_report.x
  )

# Reconstruct absolute T1 values from reported changes
data_daly_change <- data_daly_change %>%
  ungroup() %>%
  mutate(
    value_t1_absolute = case_when(
      unit_t0 == "%" ~ value_t0 + value_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_t0 * (1 + value_t1 / 100),
      TRUE ~ value_t0 + value_t1
    ),
    value_converted_t1_absolute = case_when(
      unit_t0 == "%" ~ value_converted_t0 + value_converted_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_converted_t0 * (1 + value_converted_t1 / 100),
      TRUE ~ value_converted_t0 + value_converted_t1
    ),
    # For % change: scale SD by T0 mean / 100 to convert to original units
    sd_t1_absolute = case_when(
      unit_t0 == "%" ~ sd_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_t0 * (sd_t1 / 100),
      TRUE ~ sd_t1
    ),
    sd_converted_t1_absolute = case_when(
      unit_t0 == "%" ~ sd_converted_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_converted_t0 * (sd_converted_t1 / 100),
      TRUE ~ sd_converted_t1
    ),
    se_t1_absolute = case_when(
      unit_t0 == "%" ~ se_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_t0 * (se_t1 / 100),
      TRUE ~ se_t1
    ),
    se_converted_t1_absolute = case_when(
      unit_t0 == "%" ~ se_converted_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_converted_t0 * (se_converted_t1 / 100),
      TRUE ~ se_converted_t1
    ),
    lower_t1_absolute = case_when(
      unit_t0 == "%" ~ value_t0 + lower_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_t0 * (1 + lower_t1 / 100),
      TRUE ~ value_t0 + lower_t1
    ),
    lower_converted_t1_absolute = case_when(
      unit_t0 == "%" ~ value_converted_t0 + lower_converted_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_converted_t0 * (1 + lower_converted_t1 / 100),
      TRUE ~ value_converted_t0 + lower_converted_t1
    ),
    upper_t1_absolute = case_when(
      unit_t0 == "%" ~ value_t0 + upper_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_t0 * (1 + upper_t1 / 100),
      TRUE ~ value_t0 + upper_t1
    ),
    upper_converted_t1_absolute = case_when(
      unit_t0 == "%" ~ value_converted_t0 + upper_converted_t1,
      unit_t1 %in% c("%, change-in", "% loss, change-in") ~
        value_converted_t0 * (1 + upper_converted_t1 / 100),
      TRUE ~ value_converted_t0 + upper_converted_t1
    )
  ) %>%
  # Replace original T1 values and update units to match T0
  mutate(
    value_t1           = value_t1_absolute,
    value_converted_t1 = value_converted_t1_absolute,
    sd_t1              = sd_t1_absolute,
    sd_converted_t1    = sd_converted_t1_absolute,
    se_t1              = se_t1_absolute,
    se_converted_t1    = se_converted_t1_absolute,
    lower_t1           = lower_t1_absolute,
    lower_converted_t1 = lower_converted_t1_absolute,
    upper_t1           = upper_t1_absolute,
    upper_converted_t1 = upper_converted_t1_absolute,
    unit_t1            = unit_t0,
    unit_converted_t1  = unit_converted_t0
  ) %>%
  dplyr::select(-ends_with("_absolute"))

# Replace these citations in the main dataset with the reconstructed values
data_change_all <- data_change_all %>%
  filter(!(citation %in% c("Daly 2014", "Griffin 2013", "Formica 2020", "Mitchell 2021") &
             !measure_subdomain %in% c("Muscles", "Bones"))) %>%
  bind_rows(data_daly_change)

# Set the within-subject correlation for all change-score calculations.
# within_r comes from section 0b: 0.85 in the main analysis, 0.70 or 0.95 in
# the correlation sensitivity analysis (scripts/Sensitivity_Correlation.R).
data_change_all <- data_change_all %>% mutate(correlation = within_r)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 7. CALCULATE PERCENT CHANGE AND SD OF PERCENT CHANGE ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# % change = (T1 - T0) / T0 * 100
# SD of % change using the propagation-of-error formula:
#   SD_pct = sqrt(SD_T0^2 + SD_T1^2 - 2 * r * SD_T0 * SD_T1) / T0 * 100
# r = within_r (section 0b), the same correlation used for every pooled change
# score. Until 12 Nov 2026 this step used r = 0.90; aligned to within_r by
# Jenn's decision so the whole pipeline uses one value. These percent-change
# SDs feed the md_pct_* and hedgesg_pct_* columns.

data_change_all <- data_change_all %>%
  mutate(
    pct_change = ifelse(
      !is.na(value_t0) & !is.na(value_t1) & value_t0 != 0,
      (value_t1 - value_t0) / value_t0 * 100,
      NA_real_
    ),
    pct_change_converted = ifelse(
      !is.na(value_converted_t0) & !is.na(value_converted_t1) &
        value_converted_t0 != 0,
      (value_converted_t1 - value_converted_t0) / value_converted_t0 * 100,
      NA_real_
    ),
    # SD of % change at r = within_r (0.85 in the main analysis)
    sd_pct_change_r = ifelse(
      !is.na(sd_t0) & !is.na(sd_t1) & value_t0 != 0,
      sqrt(sd_t0^2 + sd_t1^2 - 2 * within_r * sd_t0 * sd_t1) / value_t0 * 100,
      NA_real_
    ),
    sd_pct_change_converted_r = ifelse(
      !is.na(sd_converted_t0) & !is.na(sd_converted_t1) & value_converted_t0 != 0,
      sqrt(sd_converted_t0^2 + sd_converted_t1^2 -
             2 * within_r * sd_converted_t0 * sd_converted_t1) / value_converted_t0 * 100,
      NA_real_
    )
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 8. PAIR INTERVENTION AND CONTROL GROUPS ON THE SAME ROW ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Create a unique group identifier combining index, group_id, sub_group1, and
# analytical_population to handle multi-arm trials and subgroups unambiguously
data_change_all$ugid <- paste(
  data_change_all$index, ": ",
  data_change_all$group_id, " ",
  data_change_all$sub_group1,
  data_change_all$analytical_population
)

# Variable IDs for matching pre- and post-intervention observations
data_change_all <- data_change_all %>%
  mutate(
    pre_varid  = paste(analytical_population, adjustments, comparison, sub_group1,
                       measure_domain, measure_reported,
                       time_t0, time_unit_t0, statistic_t0, unit_converted_t0),
    post_varid = paste(analytical_population, adjustments, comparison, sub_group1,
                       measure_domain, measure_reported,
                       time_t1, time_unit_t1, statistic_t0, unit_converted_t1)
  )

## 8a. Match intervention groups ####
data_MA <- data_comp %>%
  left_join(
    data_change_all %>% dplyr::select(index, citation, group_id, sub_group1, ugid),
    by = c("citation", "index", "group_id"),
    multiple = "all"
  ) %>%
  distinct() %>%
  dplyr::select(-group_id) %>%
  filter(!is.na(ugid))

## 8b. Match control groups (comparator) ####
data_MA <- data_MA %>%
  left_join(
    data_change_all %>%
      dplyr::select(index, citation, group_id, sub_group1, ugid,
                    measure_cleaned, analytical_population, measure_domain),
    by = c("index", "citation", "sub_group1", "comparator" = "group_id"),
    multiple = "all"
  ) %>%
  distinct() %>%
  rename(ugid_ctrl = ugid.y, ugid_int = ugid.x) %>%
  dplyr::select(-comparator)

## 8c. Merge intervention group data ####
data_MA <- data_MA %>%
  left_join(
    data_change_all,
    by = c("index", "citation", "ugid_int" = "ugid",
           "measure_cleaned", "analytical_population",
           "measure_domain", "sub_group1")
  ) %>%
  distinct() %>%
  mutate(
    value_int_t0 = value_converted_t0, sd_int_t0 = sd_converted_t0,
    se_int_t0    = se_converted_t0,    n_int_t0   = n_t0,
    lower_int_t0 = lower_converted_t0, upper.int_t0 = upper_converted_t0,
    unit_int_t0  = unit_converted_t0,
    value_int_t1 = value_converted_t1, sd_int_t1 = sd_converted_t1,
    se_int_t1    = se_converted_t1,    n_int_t1   = n_t1,
    lower_int_t1 = lower_converted_t1, upper.int_t1 = upper_converted_t1,
    unit_int_t1  = unit_converted_t1,
    pct_change_int    = pct_change_converted,
    sd_pct_change_int = sd_pct_change_converted_r
  ) %>%
  dplyr::select(!c(
    value_t0, sd_t0, se_t0, n_t0, lower_t0, upper_t0, range_type_t0,
    value_converted_t0, sd_converted_t0, se_converted_t0,
    lower_converted_t0, upper_converted_t0, unit_converted_t0,
    value_t1, sd_t1, se_t1, n_t1, lower_t1, upper_t1, unit_t0,
    range_type_t1, value_converted_t1, sd_converted_t1, se_converted_t1,
    lower_converted_t1, upper_converted_t1, unit_converted_t1,
    source.y, source.x, pct_change_converted, pct_change,
    sd_pct_change_r, sd_pct_change_converted_r
  ))

## 8d. Merge control group data ####
data_MA <- data_MA %>%
  left_join(
    data_change_all,
    by = c("index", "citation", "measure_cleaned",
           "ugid_ctrl" = "ugid", "analytical_population",
           "adjustments", "sub_group1"),
    keep = FALSE
  ) %>%
  distinct() %>%
  mutate(
    value_ctrl_t0 = value_converted_t0, sd_ctrl_t0 = sd_converted_t0,
    se_ctrl_t0    = se_converted_t0,    n_ctrl_t0   = n_t0,
    lower_ctrl_t0 = lower_converted_t0, upper.ctrl_t0 = upper_converted_t0,
    unit_ctrl_t0  = unit_converted_t0,
    value_ctrl_t1 = value_converted_t1, sd_ctrl_t1 = sd_converted_t1,
    se_ctrl_t1    = se_converted_t1,    n_ctrl_t1   = n_t1,
    lower_ctrl_t1 = lower_converted_t1, upper.ctrl_t1 = upper_converted_t1,
    unit_ctrl_t1  = unit_converted_t1,
    pct_change_ctrl    = pct_change_converted,
    sd_pct_change_ctrl = sd_pct_change_converted_r
  ) %>%
  dplyr::select(!c(
    value_t0, sd_t0, se_t0, n_t0, lower_t0, upper_t0, range_type_t0,
    value_converted_t0, sd_converted_t0, se_converted_t0,
    lower_converted_t0, upper_converted_t0, unit_converted_t0,
    value_t1, sd_t1, se_t1, n_t1, lower_t1, upper_t1, range_type_t1,
    value_converted_t1, sd_converted_t1, se_converted_t1,
    lower_converted_t1, upper_converted_t1, unit_converted_t1,
    study_design.y, pct_change_converted, pct_change,
    sd_pct_change_r, sd_pct_change_converted_r
  ))

## 8e. Clean up duplicate suffix columns from joins ####
data_MA <- data_MA %>%
  dplyr::select(-c(
    primary_report.y, comparison.y, measure_domain.y, study_type.y,
    study_design.x, correlation.y, measure_subdomain.y, measure_binned.y,
    measure_reported.y, statistic_t0.y, statistic_t1.y,
    pre_varid.y, post_varid.y,
    time_t1.y, time_unit_t1.y, time_t0.y, time_unit_t0.y, source.y
  )) %>%
  rename(
    study_type        = study_type.x,
    measure_domain    = measure_domain.x,
    source            = source.x,
    primary_report    = primary_report.x,
    comparison        = comparison.x,
    correlation       = correlation.x,
    measure_binned    = measure_binned.x,
    measure_subdomain = measure_subdomain.x,
    measure_reported  = measure_reported.x,
    statistic_t0      = statistic_t0.x,
    statistic_t1      = statistic_t1.x,
    time_unit_t0      = time_unit_t0.x,
    time_unit_t1      = time_unit_t1.x,
    time_t0           = time_t0.x,
    time_t1           = time_t1.x,
    pre_varid         = pre_varid.x,
    post_varid        = post_varid.x
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 9. CALCULATE WITHIN-GROUP CHANGE SCORES USING escalc() ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# metafor::escalc(measure = "MC") computes the mean change (T1 - T0) and its
# variance, accounting for the within-subject correlation r = 0.85.
# This is done separately for control and intervention groups so that
# their change scores can later be differenced to give the between-group MD.

## 9a. Control group within-group change ####
data_MA <- metafor::escalc(
  measure = "MC",
  data    = data_MA %>% dplyr::filter(comparison == "Summary"),
  append  = TRUE,
  m1i     = value_ctrl_t1,
  m2i     = value_ctrl_t0,
  sd1i    = sd_ctrl_t1,
  sd2i    = sd_ctrl_t0,
  ni      = n_ctrl_t1,
  ri      = correlation
)

# Set yi/vi to NA for non-mean statistics (medians, geometric means, etc.)
# to prevent those from entering pooled models
data_MA <- data_MA %>%
  mutate(
    yi = ifelse(statistic_t0 %in% c("Absolute value", "Mean", "Average",
                                    "Geometric mean", "LSM",
                                    "Mean transformed (Median)"), yi, NA),
    vi = ifelse(statistic_t0 %in% c("Absolute value", "Mean", "Average",
                                    "Geometric mean", "LSM",
                                    "Mean transformed (Median)"), vi, NA)
  )

data_MA <- data_MA %>%
  mutate(
    mc_ctrl     = yi,
    mc_var_ctrl = vi,
    mc_sd_ctrl  = sqrt(sd_ctrl_t0^2 + sd_ctrl_t1^2 -
                         2 * correlation * sd_ctrl_t0 * sd_ctrl_t1),
    mc_se_ctrl  = vi^0.5,
    mc_lc_ctrl  = yi - 1.96 * vi^0.5,
    mc_uc_ctrl  = yi + 1.96 * vi^0.5,
    comparison2 = ifelse(!is.na(mc_ctrl), "Within2", NA),
    unit_ctrl_t1 = if_else(!is.na(mc_ctrl),
                           paste0(unit_ctrl_t1, ", change-in2"),
                           unit_ctrl_t1)
  ) %>%
  filter(comparison == "Summary")

## 9b. Intervention group within-group change ####
data_MA <- metafor::escalc(
  measure = "MC",
  data    = data_MA %>% dplyr::filter(comparison == "Summary"),
  append  = TRUE,
  m1i     = value_int_t1,
  m2i     = value_int_t0,
  sd1i    = sd_int_t1,
  sd2i    = sd_int_t0,
  ni      = n_int_t1,
  ri      = correlation
)

data_MA <- data_MA %>%
  mutate(
    yi = ifelse(statistic_t0 %in% c("Absolute value", "Mean", "Average",
                                    "Geometric mean", "LSM",
                                    "Mean transformed (Median)"), yi, NA),
    vi = ifelse(statistic_t0 %in% c("Absolute value", "Mean", "Average",
                                    "Geometric mean", "LSM",
                                    "Mean transformed (Median)"), vi, NA)
  )

data_MA <- data_MA %>%
  mutate(
    mc_int     = yi,
    mc_var_int = vi,
    mc_sd_int  = sqrt(sd_int_t0^2 + sd_int_t1^2 -
                        2 * correlation * sd_int_t0 * sd_int_t1),
    mc_se_int  = vi^0.5,
    mc_lc_int  = yi - 1.96 * vi^0.5,
    mc_uc_int  = yi + 1.96 * vi^0.5,
    comparison3  = ifelse(!is.na(mc_int), "Within2", NA),
    unit_int_t1  = if_else(!is.na(mc_int),
                           paste0(unit_int_t1, ", change-in2"),
                           unit_int_t1)
  ) %>%
  filter(comparison == "Summary")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 10. RECONSTRUCT COMBINED LONG DATASET WITH WITHIN-GROUP CHANGE ROWS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Extract the calculated control-group change rows and reshape to match
# the column structure of data_outcomes so they can be stacked
data_MC_ctrl <- data_MA %>%
  dplyr::select(
    index, citation, study_design, treatment_type, comparator_type,
    primary_comparison, analytical_population, measure_cleaned, adjustments,
    ugid_int, ugid_ctrl, study_type, sub_group1, comparison, correlation,
    measure_domain, measure_subdomain, measure_binned, measure_reported,
    time_t1, time_unit_t1, statistic_t0, unit_ctrl_t1, n_ctrl_t1,
    mc_ctrl, mc_sd_ctrl, mc_se_ctrl, mc_lc_ctrl, mc_uc_ctrl,
    comparison2, group_id.y, pct_change_ctrl, sd_pct_change_ctrl
  ) %>%
  rename(
    time          = time_t1,
    time_unit     = time_unit_t1,
    statistic     = statistic_t0,
    unit          = unit_ctrl_t1,
    value         = mc_ctrl,
    se            = mc_se_ctrl,
    sd            = mc_sd_ctrl,
    lower         = mc_lc_ctrl,
    upper         = mc_uc_ctrl,
    n             = n_ctrl_t1,
    group_id      = group_id.y,
    pct_change    = pct_change_ctrl,
    sd_pct_change = sd_pct_change_ctrl
  )

data_MC_int <- data_MA %>%
  dplyr::select(
    index, citation, study_design, treatment_type, comparator_type,
    primary_comparison, study_type, analytical_population, measure_cleaned,
    adjustments, ugid_int, ugid_ctrl, sub_group1, comparison,
    measure_domain, measure_subdomain, measure_binned, measure_reported,
    correlation, time_t1, time_unit_t1, statistic_t0, unit_int_t1,
    group_id.x, mc_int, n_int_t1, mc_se_int, mc_sd_int,
    mc_lc_int, mc_uc_int, comparison3, pct_change_int, sd_pct_change_int
  ) %>%
  rename(
    time          = time_t1,
    time_unit     = time_unit_t1,
    statistic     = statistic_t0,
    unit          = unit_int_t1,
    value         = mc_int,
    se            = mc_se_int,
    sd            = mc_sd_int,
    lower         = mc_lc_int,
    upper         = mc_uc_int,
    n             = n_int_t1,
    group_id      = group_id.x,
    pct_change    = pct_change_int,
    sd_pct_change = sd_pct_change_int
  )

# Stack: original outcomes + calculated within-group change rows for both arms
data_ctrl         <- bind_rows(data_MC_ctrl, data_outcomes)
data_combined_all <- bind_rows(data_ctrl, data_MC_int)

# Consolidate comparison labels (Within2 rows take precedence over Within and Summary)
data_combined_all <- data_combined_all %>%
  mutate(comparison = coalesce(comparison3, comparison2, comparison)) %>%
  dplyr::select(-c(comparison2, comparison3))

# Propagate converted values to the newly computed Within2 rows
data_combined_all <- data_combined_all %>%
  mutate(
    value_converted  = if_else(comparison == "Within2" & primary_comparison == "Y",
                               value, value_converted),
    unit_converted   = if_else(comparison == "Within2" & primary_comparison == "Y",
                               unit,  unit_converted),
    se_converted     = if_else(comparison == "Within2" & primary_comparison == "Y",
                               se,    se_converted),
    sd_converted     = if_else(comparison == "Within2" & primary_comparison == "Y",
                               sd,    sd_converted),
    lower_converted  = if_else(comparison == "Within2" & primary_comparison == "Y",
                               lower, lower_converted),
    upper_converted  = if_else(comparison == "Within2" & primary_comparison == "Y",
                               upper, upper_converted),
    # Also fill in cases where the converted column is still NA
    value_converted  = if_else(comparison == "Within2" & is.na(value_converted),
                               value, value_converted),
    unit_converted   = if_else(comparison == "Within2" & is.na(unit_converted),
                               unit,  unit_converted),
    se_converted     = if_else(comparison == "Within2" & is.na(se_converted),
                               se,    se_converted),
    sd_converted     = if_else(comparison == "Within2" & is.na(sd_converted),
                               sd,    sd_converted),
    lower_converted  = if_else(comparison == "Within2" & is.na(lower_converted),
                               lower, lower_converted),
    upper_converted  = if_else(comparison == "Within2" & is.na(upper_converted),
                               upper, upper_converted)
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 11. CALCULATE % CHANGE FOR STUDIES REPORTING ONLY WITHIN-GROUP CHANGES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Daly 2014, Formica 2020, Griffin 2013, Mitchell 2021, Poddar 2013, and Sayer 2017
# reported within-group change values directly. We need % change and its SD to
# feed the percent-change meta-analyses. These are calculated by joining the
# baseline mean and SD onto the within-group change rows.

data_combined_all <- data_combined_all %>% mutate(row_id = row_number())

# Extract baseline values (T0 summary rows)
baseline_df <- data_combined_all %>%
  filter(
    measure_domain == "Outcome",
    time == 0,
    citation %in% c("Mitchell 2021", "Sayer 2017", "Poddar 2013",
                    "Daly 2014", "Formica 2020", "Griffin 2013")
  ) %>%
  transmute(
    citation,
    measure_cleaned,
    sub_group1,
    group_id,
    baseline_value = value_converted,
    baseline_sd    = sd_converted
  )

# Filter to within-group change rows for the same citations, excluding known
# duplicates or problematic rows
change_df <- data_combined_all %>%
  filter(
    comparison     == "Within",
    measure_domain == "Outcome",
    citation %in% c("Mitchell 2021", "Sayer 2017", "Poddar 2013",
                    "Daly 2014", "Griffin 2013", "Formica 2020"),
    !(citation == "Sayer 2017"   & measure_reported == "Weight loss"),
    !(citation == "Mitchell 2021" & source == "Table 4"),
    !(citation == "Griffin 2013"  & measure_reported %in%
        c("Loss of initial fat", "Loss of initial weight")),
    !(citation == "Formica 2020"  & measure_subdomain == "Muscles"),
    !(citation == "Daly 2014"     & measure_subdomain %in% c("Muscles", "Bones"))
  )

# Join baseline to change rows and compute % change and its SD
change_with_pct <- change_df %>%
  left_join(baseline_df, by = c("citation", "measure_cleaned", "group_id")) %>%
  mutate(
    pct_change = ifelse(
      !is.na(baseline_value) & baseline_value != 0 & !is.na(value_converted),
      (value_converted / baseline_value) * 100,
      NA_real_
    ),
    sd_pct_change = ifelse(
      !is.na(baseline_sd) & !is.na(sd_converted) & baseline_value != 0,
      # r = within_r (section 0b); was 0.90 until 12 Nov 2026
      sqrt(baseline_sd^2 + sd_converted^2 -
             2 * within_r * baseline_sd * sd_converted) / baseline_value * 100,
      NA_real_
    )
  ) %>%
  filter(!is.na(pct_change)) %>%
  dplyr::select(row_id, pct_change, sd_pct_change)

# Merge back using row_id, prioritizing newly calculated values
data_combined_all <- data_combined_all %>%
  left_join(change_with_pct, by = "row_id") %>%
  mutate(
    pct_change    = coalesce(pct_change.y,    pct_change.x),
    sd_pct_change = coalesce(sd_pct_change.y, sd_pct_change.x)
  ) %>%
  dplyr::select(-ends_with(".x"), -ends_with(".y"), -row_id)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 12. PREPARE WITHIN-GROUP DATASET FOR MD/SMD CALCULATION ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Filter to rows containing within-group change values (both originally
# reported "Within" rows and the computed "Within2" rows from Section 9),
# then pair them by intervention and control group.

data_within <- data_combined_all %>%
  filter(
    comparison %in% c("Within", "Within2"),
    !(citation == "Zhu 2022" & group_id == "Processed meat")
  ) %>%
  dplyr::select(-ugid_int, -ugid_ctrl)

# For Poddar 2013: exclude the full-study Within2 rows -- the phase-specific
# rows (0-6 and 6-12 months) are used instead
data_within <- data_within %>%
  filter(!(citation == "Poddar 2013" & comparison == "Within2"))

# Where both a reported Within and a computed Within2 row exist for the same
# study and outcome, keep only Within2 (the computed version corrected for
# r = 0.85). This ensures a consistent correlation assumption across all studies.
data_within_filtered <- data_within %>%
  group_by(index, measure_cleaned) %>%
  mutate(has_both = any(comparison == "Within") & any(comparison == "Within2")) %>%
  filter(!(has_both & comparison == "Within")) %>%
  ungroup() %>%
  dplyr::select(-has_both)

# Drop Griffin 2013 rows where weight was reported in % (keeps kg rows only)
data_within_filtered <- data_within_filtered %>%
  filter(!(citation == "Griffin 2013" & measure_cleaned == "Body weight" &
             unit == "%, change-in")) %>%
  filter(!(citation == "Griffin 2013" & measure_cleaned == "Body fat" &
             unit == "% loss, change-in"))

# Unique group identifier and variable ID for matching
data_within_filtered$ugid <- paste(
  data_within_filtered$index, ": ",
  data_within_filtered$group_id, " ",
  data_within_filtered$sub_group1,
  data_within_filtered$analytical_population
)

data_within_filtered <- data_within_filtered %>%
  mutate(varid = paste(analytical_population, adjustments, comparison,
                       measure_cleaned, time, time_unit, statistic, unit_converted))

## Pair intervention and control groups ####
data_MD <- data_comp %>%
  left_join(
    data_within_filtered %>% dplyr::select(index, group_id, ugid, sub_group1),
    by = c("index", "group_id"),
    multiple = "all"
  ) %>%
  distinct() %>%
  rename(ugid_int = ugid) %>%
  dplyr::select(-group_id)

data_MD <- data_MD %>%
  left_join(
    data_within_filtered %>% dplyr::select(index, group_id, ugid, sub_group1),
    by = c("index", "comparator" = "group_id", "sub_group1"),
    multiple = "all"
  ) %>%
  distinct() %>%
  rename(ugid_ctrl = ugid) %>%
  dplyr::select(-comparator)

# Merge control group data
data_MD <- data_MD %>%
  left_join(data_within_filtered,
            by = c("index", "citation", "ugid_ctrl" = "ugid", "sub_group1"),
            multiple = "all") %>%
  distinct() %>%
  mutate(
    value_ctrl         = value_converted,
    sd_ctrl            = sd_converted,
    se_ctrl            = se_converted,
    n_ctrl             = n,
    lower_ctrl         = lower_converted,
    upper_ctrl         = upper_converted,
    unit_ctrl          = unit_converted,
    pct_change_ctrl    = pct_change,
    sd_pct_change_ctrl = sd_pct_change,
    group_id_ctrl      = group_id
  ) %>%
  dplyr::select(!c(
    value, sd, se, n, lower, upper, study_design.y, group_id,
    value_converted, sd_converted, se_converted, unit,
    lower_converted, upper_converted, unit_converted,
    treatment_type.y, comparator_type.y, primary_comparison.y,
    pct_change, sd_pct_change
  )) %>%
  rename(
    study_design       = study_design.x,
    treatment_type     = treatment_type.x,
    comparator_type    = comparator_type.x,
    primary_comparison = primary_comparison.x
  )

# Merge intervention group data
data_MD <- data_MD %>%
  left_join(
    data_within_filtered,
    by = c("index", "analytical_population", "adjustments", "time", "time_unit",
           "sub_group1", "citation", "study_type", "measure_cleaned",
           "measure_domain", "measure_subdomain", "measure_binned",
           "measure_reported", "ugid_int" = "ugid")
  ) %>%
  distinct() %>%
  mutate(
    value_int         = value_converted,
    sd_int            = sd_converted,
    se_int            = se_converted,
    n_int             = n,
    lower_int         = lower_converted,
    upper_int         = upper_converted,
    unit_int          = unit_converted,
    pct_change_int    = pct_change,
    group_id_int      = group_id,
    sd_pct_change_int = sd_pct_change
  ) %>%
  dplyr::select(!c(
    value, sd, se, n, lower, upper, value_converted, sd_converted,
    se_converted, lower_converted, upper_converted, unit_converted,
    source.x, source.y, unit,
    primary_comparison.y, comparator_type.y, treatment_type.y,
    correlation.y, range_type.y, statistic.y, primary_report.y,
    comparison.y, study_design.y, pct_change
  )) %>%
  rename(
    treatment_type     = treatment_type.x,
    comparator_type    = comparator_type.x,
    primary_comparison = primary_comparison.x,
    primary_report     = primary_report.x,
    correlation        = correlation.x,
    range_type         = range_type.x,
    statistic          = statistic.x,
    comparison         = comparison.x,
    study_design       = study_design.x
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 13. ASSIGN REPORTED % CHANGE VALUES FOR MUSCLE AND BONE OUTCOMES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Formica 2020, Daly 2014, and Haub 2002 reported muscle/bone outcomes as
# % change directly. These are used in place of the calculated values.

data_MD <- data_MD %>%
  mutate(
    pct_change_ctrl = case_when(
      citation == "Formica 2020" & measure_subdomain == "Muscles" ~ value_ctrl,
      citation == "Daly 2014"    & measure_subdomain %in% c("Muscles", "Bones") ~ value_ctrl,
      citation == "Haub 2002"    & measure_cleaned == "Thigh muscle cross-sectional area" ~ value_ctrl,
      TRUE ~ pct_change_ctrl
    ),
    pct_change_int = case_when(
      citation == "Formica 2020" & measure_subdomain == "Muscles" ~ value_int,
      citation == "Daly 2014"    & measure_subdomain %in% c("Muscles", "Bones") ~ value_int,
      citation == "Haub 2002"    & measure_cleaned == "Thigh muscle cross-sectional area" ~ value_int,
      TRUE ~ pct_change_int
    ),
    sd_pct_change_ctrl = case_when(
      citation == "Formica 2020" & measure_subdomain == "Muscles" ~ sd_ctrl,
      citation == "Daly 2014"    & measure_subdomain %in% c("Muscles", "Bones") ~ sd_ctrl,
      citation == "Haub 2002"    & measure_cleaned == "Thigh muscle cross-sectional area" ~ sd_ctrl,
      TRUE ~ sd_pct_change_ctrl
    ),
    sd_pct_change_int = case_when(
      citation == "Formica 2020" & measure_subdomain == "Muscles" ~ sd_int,
      citation == "Daly 2014"    & measure_subdomain %in% c("Muscles", "Bones") ~ sd_int,
      citation == "Haub 2002"    & measure_cleaned == "Thigh muscle cross-sectional area" ~ sd_int,
      TRUE ~ sd_pct_change_int
    )
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 14. CALCULATE BETWEEN-GROUP EFFECT SIZES (MD, SMD) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 14a. Mean difference in absolute change (MD) ####
data_MD2 <- metafor::escalc(
  measure = "MD",
  data    = data_MD,
  append  = TRUE,
  m1i     = value_int,
  m2i     = value_ctrl,
  sd1i    = sd_int,
  sd2i    = sd_ctrl,
  n1i     = n_int,
  n2i     = n_ctrl
)

data_MD2 <- data_MD2 %>%
  mutate(
    yi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), yi, NA),
    vi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), vi, NA)
  ) %>%
  mutate(
    MD_bg     = yi,
    MD_var_bg = vi,
    MD_se_bg  = sqrt(vi),
    MD_lc_bg  = yi - 1.96 * vi^0.5,
    MD_uc_bg  = yi + 1.96 * vi^0.5
  ) %>%
  dplyr::select(-yi, -vi)

## 14b. Mean difference in percent change (MD_pct) ####
data_MD2 <- metafor::escalc(
  measure = "MD",
  data    = data_MD2,
  append  = TRUE,
  m1i     = pct_change_int,
  m2i     = pct_change_ctrl,
  sd1i    = sd_pct_change_int,
  sd2i    = sd_pct_change_ctrl,
  n1i     = n_int,
  n2i     = n_ctrl
)

data_MD2 <- data_MD2 %>%
  mutate(
    yi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), yi, NA),
    vi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), vi, NA)
  ) %>%
  mutate(
    MD_pct_bg     = yi,
    MD_pct_var_bg = vi,
    MD_pct_se_bg  = sqrt(vi),
    MD_pct_lc_bg  = yi - 1.96 * vi^0.5,
    MD_pct_uc_bg  = yi + 1.96 * vi^0.5
  ) %>%
  dplyr::select(-yi, -vi)

## 14c. Standardized mean difference -- absolute (Hedges' g) ####
data_MD2 <- metafor::escalc(
  measure = "SMD",
  data    = data_MD2,
  m1i     = value_int,
  m2i     = value_ctrl,
  sd1i    = sd_int,
  sd2i    = sd_ctrl,
  n1i     = n_int,
  n2i     = n_ctrl
)

data_MD2 <- data_MD2 %>%
  mutate(
    yi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), yi, NA),
    vi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), vi, NA)
  ) %>%
  mutate(
    hedgesg     = yi,
    hedgesg_var = vi,
    hedgesg_se  = vi^0.5,
    hedgesg_lc  = yi - 1.96 * vi^0.5,
    hedgesg_uc  = yi + 1.96 * vi^0.5
  ) %>%
  dplyr::select(-yi, -vi) %>%
  filter(measure_domain == "Outcome")   # drop any Beta-coefficient rows

## 14d. Standardized mean difference -- percent change (Hedges' g_pct) ####
data_MD2 <- metafor::escalc(
  measure = "SMD",
  data    = data_MD2,
  m1i     = pct_change_int,
  m2i     = pct_change_ctrl,
  sd1i    = sd_pct_change_int,
  sd2i    = sd_pct_change_ctrl,
  n1i     = n_int,
  n2i     = n_ctrl
)

data_MD2 <- data_MD2 %>%
  mutate(
    yi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), yi, NA),
    vi = ifelse(statistic %in% c("Absolute value", "Mean", "Average",
                                 "Geometric mean", "LSM",
                                 "Mean transformed (Median)"), vi, NA)
  ) %>%
  mutate(
    hedgesg_pct     = yi,
    hedgesg_pct_var = vi,
    hedgesg_pct_se  = vi^0.5,
    hedgesg_pct_lc  = yi - 1.96 * vi^0.5,
    hedgesg_pct_uc  = yi + 1.96 * vi^0.5
  ) %>%
  dplyr::select(-yi, -vi) %>%
  filter(measure_domain == "Outcome")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 15. FINAL EXCLUSIONS AND DUPLICATE HANDLING ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Remove rows with duplicate or ambiguous unit representations
# and non-included citations (Iglay 2009, Canfi 2011, Murphy 2014 excluded at
# eligibility stage; Zhu 2022 is an observational study retained for reference
# but excluded from pooled analyses).
#
# NOTE: Leidy 2007 rows with sub_group1 = NA are the combined-sample effects
# (full enrolled sample, before stratification into Pre-obese and Obese subgroups).
# These rows are RETAINED here because they are the appropriate rows for the main
# pooled analysis. The Pre-obese and Obese subgroup rows are filtered out in
# Analysis_Meat_SRMA.R; the NA rows pass those filters and serve as Leidy 2007's
# contribution to each outcome.

data_MD3 <- data_MD2 %>%
  filter(
    !(citation == "Sayer 2017"  & unit_ctrl == "%, change-in"),
    !(citation == "Li 2016"     & unit_ctrl == "%, change-in2"),
    !(citation == "Murphy 2014"),
    !(citation == "Iglay 2009"),
    !(citation == "Canfi 2011")
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 16. AGGREGATE BONE MINERAL DENSITY (Daly 2014) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Daly 2014 reported BMD at three sites (femoral neck, lumbar spine, total hip).
# These are aggregated into a single row using inverse-variance weighting for
# the MD, and simple means for all other quantities, to avoid treating the same
# study as three independent observations in the BMD pooled analysis.

bmd_sites <- c(
  "Femoral neck bone mineral density",
  "Lumbar spine bone mineral density",
  "Total hip bone mineral density"
)

bmd_data_filtered <- data_MD3 %>%
  filter(citation == "Daly 2014", measure_cleaned %in% bmd_sites)

# dplyr::summarize is written out in full: Hmisc (loaded in section 0, after
# dplyr) has its own summarize() that masks dplyr's and needs a "by" argument.
bmd_aggregated <- bmd_data_filtered %>%
  dplyr::summarize(
    # Inverse-variance weighted pooled MD across the three BMD sites
    md_agg = {
      valid <- !is.na(MD_bg) & !is.na(MD_se_bg)
      if (!any(valid)) NA_real_ else {
        w <- 1 / (MD_se_bg[valid]^2)
        sum(w * MD_bg[valid]) / sum(w)
      }
    },
    se_agg = {
      valid <- !is.na(MD_bg) & !is.na(MD_se_bg)
      if (!any(valid)) NA_real_ else sqrt(1 / sum(1 / (MD_se_bg[valid]^2)))
    },
    md_lc_agg = md_agg - 1.96 * se_agg,
    md_uc_agg = md_agg + 1.96 * se_agg,
    # Simple means for display values and percent changes
    value_ctrl_agg      = mean(value_ctrl,      na.rm = TRUE),
    value_int_agg       = mean(value_int,        na.rm = TRUE),
    pct_change_ctrl_agg = mean(pct_change_ctrl,  na.rm = TRUE),
    pct_change_int_agg  = mean(pct_change_int,   na.rm = TRUE),
    sd_pct_change_ctrl_agg = mean(sd_pct_change_ctrl, na.rm = TRUE),
    sd_pct_change_int_agg  = mean(sd_pct_change_int,  na.rm = TRUE),
    # Preserve metadata
    citation              = first(citation),
    treatment_type        = first(treatment_type),
    comparator_type       = first(comparator_type),
    group_id_ctrl         = first(group_id_ctrl),
    group_id_int          = first(group_id_int),
    time                  = first(time),
    time_unit             = first(time_unit),
    comparison            = first(comparison),
    n_int                 = first(n_int),
    n_ctrl                = first(n_ctrl),
    index                 = first(index),
    ugid_int              = first(ugid_int),
    ugid_ctrl             = first(ugid_ctrl),
    sub_group1            = first(sub_group1),
    analytical_population = first(analytical_population),
    adjustments           = first(adjustments),
    study_type            = first(study_type),
    measure_domain        = first(measure_domain),
    measure_subdomain     = first(measure_subdomain),
    measure_binned        = first(measure_binned),
    measure_reported      = first(measure_reported),
    statistic             = first(statistic),
    group_id              = first(group_id),
    primary_report        = first(primary_report),
    range_type            = first(range_type),
    varid.x               = first(varid.x),
    sd_ctrl               = first(sd_ctrl),
    se_ctrl               = first(se_ctrl),
    lower_ctrl            = first(lower_ctrl),
    upper_ctrl            = first(upper_ctrl),
    unit_ctrl             = first(unit_ctrl),
    study_design          = first(study_design),
    varid.y               = first(varid.y),
    sd_int                = first(sd_int),
    se_int                = first(se_int),
    lower_int             = first(lower_int),
    upper_int             = first(upper_int),
    unit_int              = first(unit_int),
    hedgesg               = first(hedgesg),
    hedgesg_var           = first(hedgesg_var),
    hedgesg_se            = first(hedgesg_se),
    hedgesg_lc            = first(hedgesg_lc),
    hedgesg_uc            = first(hedgesg_uc),
    .groups = "drop"
  ) %>%
  mutate(
    measure_cleaned    = "Aggregated BMD",
    MD_bg              = md_agg,
    MD_se_bg           = se_agg,
    MD_lc_bg           = md_lc_agg,
    MD_uc_bg           = md_uc_agg,
    value_ctrl         = value_ctrl_agg,
    value_int          = value_int_agg,
    pct_change_ctrl    = pct_change_ctrl_agg,
    pct_change_int     = pct_change_int_agg,
    sd_pct_change_ctrl = sd_pct_change_ctrl_agg,
    sd_pct_change_int  = sd_pct_change_int_agg
  ) %>%
  dplyr::select(-md_agg, -se_agg, -md_lc_agg, -md_uc_agg,
                -value_ctrl_agg, -value_int_agg,
                -pct_change_ctrl_agg, -pct_change_int_agg,
                -sd_pct_change_ctrl_agg, -sd_pct_change_int_agg)

data_MD3_agg <- bind_rows(data_MD3, bmd_aggregated) %>%
  arrange(index)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 17. MERGE STUDY-LEVEL REVIEW VARIABLES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Remove the weight-loss row for Magkos 2022 from Review Data (only the
# weight-maintenance phase is included in the meta-analysis) and the
# weight-loss row for Zhu 2022 (secondary analysis, not in primary MA)
data_review2 <- data_review %>%
  filter(
    !(citation == "Magkos 2022" & intended_energy_balance_of_subjects == "Weight loss"),
    !(citation == "Zhu 2022"    & intended_energy_balance_of_subjects == "Weight loss")
  )

# Create a join key for Poddar 2013 and Benassi-Evans 2009 so that each sub_group1 phase row 
# inherits the correct study-level covariates from the Review Data sheet.
# The full-study rows (Poddar 0-12 mos, Benassi-Evans 0-52 wks) reuse the
# weight-loss review record to carry study-level covariates. Their duration is
# corrected in section 18, and their energy-balance label is relabelled there.
data_MD3_agg <- data_MD3_agg %>%
  mutate(energy_balance_key = case_when(
    citation == "Poddar 2013" & grepl("0-12", sub_group1)                                          ~ "Weight loss",
    citation == "Benassi-Evans 2009" & grepl("0-52", sub_group1)                                   ~ "Weight loss",
    citation %in% c("Poddar 2013", "Benassi-Evans 2009") & grepl("Weight loss", sub_group1)        ~ "Weight loss",
    citation %in% c("Poddar 2013", "Benassi-Evans 2009") & grepl("Weight maintenance", sub_group1) ~ "Weight maintenance",
    TRUE ~ NA_character_
  ))

data_review2 <- data_review2 %>%
  mutate(energy_balance_key = case_when(
    citation %in% c("Poddar 2013", "Benassi-Evans 2009") ~ intended_energy_balance_of_subjects,
    TRUE ~ NA_character_
  ))

# Ensure index is character in both datasets for a clean join
data_MD3_agg <- data_MD3_agg %>% mutate(index = as.character(index))
data_review2  <- data_review2  %>% mutate(index = as.character(index))

data_MD4 <- data_MD3_agg %>%
  left_join(data_review2,
            by      = c("index", "citation", "energy_balance_key"),
            multiple = "all",
            na_matches = "na") %>%
  filter(comparison != "Between-group difference of the within-group change") %>%
  distinct() %>%
  filter(unit_ctrl == unit_int) %>%
  dplyr::select(!c(study_type.y, study_design.y, primary_report.y,
                   group_id, energy_balance_key)) %>%
  rename(
    study_design   = study_design.x,
    study_type     = study_type.x,
    primary_report = primary_report.x
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 18. RECODES AND DERIVED VARIABLES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Duration
data_MD4$max_intervention_length_days <- as.numeric(data_MD4$max_intervention_length_days)

# Window-specific duration for the phased trials. The Review Data sheet holds one
# length per review record, but each phase row covers a different window. Set the
# length to the window each row actually measures, so the duration subgroup and
# Table 3 reflect the analyzed comparison.
#   Benassi-Evans 2009 (Mutagenesis 2009): 12-wk weight loss, maintenance to 52 wks.
#   Poddar 2013 (Appetite 2013): 6-month weight loss, 6-month maintenance.
#   The database stores Poddar's full trial as 360 days; 6 months = 180 days.
data_MD4 <- data_MD4 %>%
  mutate(max_intervention_length_days = case_when(
    citation == "Benassi-Evans 2009" & grepl("0-52",  sub_group1) ~ 364,  # 52 wks
    citation == "Benassi-Evans 2009" & grepl("12-52", sub_group1) ~ 280,  # 40 wks
    citation == "Benassi-Evans 2009" & grepl("0-12",  sub_group1) ~ 84,   # 12 wks
    citation == "Poddar 2013"        & grepl("0-12",  sub_group1) ~ 360,  # 12 mos
    citation == "Poddar 2013"        & grepl("6-12",  sub_group1) ~ 180,  # 6 mos
    citation == "Poddar 2013"        & grepl("0-6",   sub_group1) ~ 180,  # 6 mos
    TRUE ~ max_intervention_length_days
  ))
data_MD4$duration <- ifelse(data_MD4$max_intervention_length_days < 120,
                            "< 120 days", ">= 120 days")
data_MD4$duration_weeks <- round(data_MD4$max_intervention_length_days / 7, 0)

# Intervention duration in weeks, per phase, for the phased trials. This column
# comes straight from the Review Data sheet (days / 7, one value per review
# record), so before this step every phase row of a phased trial carried the
# same value (Benassi-Evans 12 weeks, Poddar 51.4 weeks) whatever window the
# row measures. Recompute it from the window-specific length set above, so it
# agrees with max_intervention_length_days on every row. Not used in any model;
# it ships in the public analytic dataset, so it should be right.
# Added 16 Nov 2026 (Jenn Peregoy).
data_MD4 <- data_MD4 %>%
  dplyr::mutate(intervention_duration_weeks = dplyr::if_else(
    citation %in% c("Benassi-Evans 2009", "Poddar 2013"),
    max_intervention_length_days / 7,
    as.numeric(intervention_duration_weeks)
  ))

# Exercise
data_MD4$anyexercise <- ifelse(data_MD4$exercise %in% c("Both", "Cardio", "Resistance"),
                               "Yes", "No")
data_MD4$resistance  <- ifelse(data_MD4$exercise %in% c("Both", "Resistance"),
                               "Yes", "No")

# Sex
# Changed 1 Dec 2026 (decided by Jenn): sex3 now follows Figure 2B, using
# pct_women from section 1c. Before, it was built from the Review Data "Sex"
# field (F and Majority F = Female; M = Male; Mixed = Mixed), which grouped
# Formica 2020, Li 2016, and Magkos 2022 differently from Figure 2B.
data_MD4 <- data_MD4 %>%
  dplyr::left_join(pct_women_tbl, by = "citation") %>%
  mutate(sex3 = case_when(
    is.na(pct_women)  ~ "Not reported",
    pct_women < 40    ~ "Mostly male",
    pct_women <= 60   ~ "Balanced",
    TRUE              ~ "Mostly female"
  ))

# BMI category
data_MD4 <- data_MD4 %>%
  mutate(obesity = case_when(
    mean_baseline_bmi < 30  ~ "Pre-obese",
    mean_baseline_bmi >= 30 ~ "Obese",
    TRUE ~ "Other"
  ))

# Weight status
data_MD4 <- data_MD4 %>%
  mutate(weight_status = case_when(
    target_population %in% c("OW/OB", "Overweight/obese",
                              "Older adults/senior;Overweight/obese",
                              "OW/OB;Prediabetes") ~ "OW/OB",
    TRUE ~ "General Pop/Mixed"
  ))

# Age status
data_MD4 <- data_MD4 %>%
  mutate(age_status = case_when(
    target_population %in% c(
      "Older adult/senior men", "Older adults/senior;Overweight/obese",
      "Older adults (>=65yrs)", "Older adults/seniors",
      "Postmenopausal women", "Women 60+ in retirement village"
    ) ~ "Seniors",
    TRUE ~ "General Pop/Mixed"
  ))

# Meat leanness
data_MD4 <- data_MD4 %>%
  mutate(lean = case_when(
    meat_exposure %in% c("Lean beef", "Lean Beef", "Lean red meat",
                         "Lean pork", "Lean beef;Poultry;Lean pork") ~ "Lean meat",
    TRUE ~ "Not lean or not specified"
  ))

# Total sample size (n_int for crossover; n_int + n_ctrl for parallel)
data_MD4$n_total <- data_MD4$n_int + data_MD4$n_ctrl
data_MD4 <- data_MD4 %>%
  mutate(n_total = case_when(
    study_design == "Crossover" ~ n_int,
    TRUE ~ n_total
  ))

# Meal control
data_MD4 <- data_MD4 %>%
  mutate(meal_control = case_when(
    meal_control_ad_lib_or_controlled == "Controlled" ~ "Controlled",
    meal_control_ad_lib_or_controlled == "Ad lib"     ~ "Ad libitum",
    TRUE ~ "Unclear"
  ))

# Energy balance of subjects (intended)
# The master labels trials without an energy target either "No intent" or, since
# 17 Nov 2026 (relabeled for the Figure 2 legend), "No energy target". Both mean the
# same thing, so both are coded "No intent" here; downstream scripts expect that value.
data_MD4 <- data_MD4 %>%
  mutate(energy_balance_subjects = case_when(
    intended_energy_balance_of_subjects == "Weight loss"        ~ "Weight loss",
    intended_energy_balance_of_subjects == "Weight maintenance" ~ "Weight maintenance",
    intended_energy_balance_of_subjects %in% c("No intent",
                                               "No energy target") ~ "No intent",
    TRUE ~ "Other"
  ))

# Energy balance between groups (intended)
data_MD4 <- data_MD4 %>%
  mutate(energy_balance_grp = case_when(
    intended_energy_balance_between_groups == "Hypercaloric" ~ "Hypercaloric",
    intended_energy_balance_between_groups == "Isocaloric"   ~ "Isocaloric",
    intended_energy_balance_between_groups == "No intent"    ~ "No intent",
    TRUE ~ "Other"
  ))

# Treatment type
data_MD4 <- data_MD4 %>%
  mutate(treatment = case_when(
    treatment_type %in% c("High Meat", "High protein") ~ "High meat/protein",
    treatment_type == "Meat type"                       ~ "Meat type",
    treatment_type == "Meat"                            ~ "Meat (vs. no meat)",
    TRUE ~ "Other"
  ))

# Geographic region
data_MD4 <- data_MD4 %>%
  mutate(region = case_when(
    population_region == "USA"       ~ "USA",
    population_region == "Australia" ~ "Australia",
    TRUE ~ "Other"
  ))

# Study-specific energy balance reclassifications (phase-level corrections)
data_MD4 <- data_MD4 %>%
  mutate(energy_balance_subjects = case_when(
    # Benassi-Evans keyed on sub_group1, not time: the 12-52 and 0-52 rows both end at week 52
    citation == "Benassi-Evans 2009" & grepl("0-52",  sub_group1) ~ "Weight loss and maintenance",
    citation == "Benassi-Evans 2009" & grepl("12-52", sub_group1) ~ "Weight maintenance",
    citation == "Benassi-Evans 2009" & grepl("0-12",  sub_group1) ~ "Weight loss",
    citation == "Poddar 2013"        & grepl("0-12", sub_group1)  ~ "Weight loss and maintenance",
    citation == "Poddar 2013"        & grepl("6-12", sub_group1)  ~ "Weight maintenance",
    citation == "Poddar 2013"        & grepl("0-6",  sub_group1)  ~ "Weight loss",
    citation == "Magkos 2022"        & time == "8"                ~ "Weight loss",
    citation == "Magkos 2022"        & time == "21"               ~ "Weight maintenance",
    TRUE ~ energy_balance_subjects
  ))

# Phase labels for Magkos 2022
data_MD4 <- data_MD4 %>%
  mutate(sub_group1 = case_when(
    citation == "Magkos 2022" & time == 8  ~ "Weight loss (0-8 wks)",
    citation == "Magkos 2022" & time == 21 ~ "Weight maintenance (8-21 wks)",
    TRUE ~ sub_group1
  ))

# Protein matching classification (override for two studies not in the Review sheet)
data_MD4 <- data_MD4 %>%
  mutate(protein_matched = case_when(
    citation %in% c("Poddar 2013", "Yamashita 1998") ~ "Protein-matched",
    TRUE ~ protein_matched
  ))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 19. RENAME DIETARY INTAKE COLUMNS TO SHORTER NAMES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

data_MD4 <- data_MD4 %>%
  rename(
    trt_pcte_protein    = trt_protein_intake_percent_e,
    comp_pcte_protein   = comp_protein_intake_percent_e,
    trt_pcte_carb       = trt_carb_intake_percent_e,
    comp_pcte_carb      = comp_carb_intake_percent_e,
    trt_pcte_fat        = trt_fat_intake_percent_e,
    comp_pcte_fat       = comp_fat_intake_percent_e,
    trt_kcal            = trt_tei_kcal_d,
    comp_kcal           = comp_tei_kcal_d,
    trt_g_kg_d_protein  = trt_protein_intake_g_kg_d,
    trt_g_protein       = trt_protein_intake_g_d,
    trt_g_carb          = trt_carb_intake_g_d,
    trt_g_fat           = trt_fat_intake_g_d,
    comp_g_kg_d_protein = comp_protein_intake_g_kg_d,
    comp_g_protein      = comp_protein_intake_g_d,
    comp_g_carb         = comp_carb_intake_g_d,
    comp_g_fat          = comp_fat_intake_g_d,
    trt_g_fiber         = trt_fiber_intake_g_d,
    comp_g_fiber        = comp_fiber_intake_g_d,
    trt_pcte_sum        = trt_sum_percent_e,
    comp_pcte_sum       = comp_sum_percent_e,
    bckgrd_redmeat      = background_diet_included_red_meat,
    lov                 = lacto_ovo_vegetarian_comparator,
    trt_manipulated     = trt_manipulated_dietary_fraction,
    comp_manipulated    = comp_manipulated_dietary_fraction,
    trt_protein_srce    = trt_primary_protein_source,
    comp_protein_srce   = comp_primary_protein_source
  )

# Between-arm macronutrient difference variables (used in meta-regression)
data_MD4 <- data_MD4 %>%
  mutate(
    diff_pcte_protein = trt_pcte_protein - comp_pcte_protein,
    diff_pcte_carb    = trt_pcte_carb    - comp_pcte_carb,
    diff_pcte_fat     = trt_pcte_fat     - comp_pcte_fat,
    diff_tei          = trt_kcal         - comp_kcal
  )


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 20. CREATE COMPOSITE OUTCOME VARIABLE ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Map individual measure names to composite categories used in the analysis.
# Central adiposity pools trunk fat mass, abdominal fat, and VAT.
# Bone mineral density pools the Daly 2014 aggregated row and any total BMD.
# Thigh muscle CSA pools femur and thigh cross-sectional area measurements.
# Thigh muscle density pools femur and thigh density measurements.

data_MD4 <- data_MD4 %>%
  mutate(measure_composite = case_when(
    measure_cleaned %in% c("Trunk fat mass", "Abdominal fat", "Visceral adipose tissue") ~
      "Central adiposity",
    measure_cleaned %in% c("Total bone mineral density", "Aggregated BMD") ~
      "Bone mineral density",
    measure_cleaned %in% c("Femur muscle cross-sectional area",
                           "Thigh muscle cross-sectional area") ~
      "Thigh muscle cross-sectional area",
    measure_cleaned %in% c("Femur muscle density", "Thigh muscle density") ~
      "Thigh muscle density",
    TRUE ~ measure_cleaned
  ))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 21. WRITE ANALYTIC DATASET ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Written with the shared Excel helper (scripts/Excel_Output_Helpers.R): styled,
# frozen header row, readable widths, and an integrity check after saving.
# Numbers are left unformatted (IDs and years must not show decimals); full
# precision is stored, and the analysis script reads the first sheet.
# analytic_out_path is set in section 0b: data/ for the main run, output/ for a
# correlation sensitivity run. Create the folder first if it does not exist.
source("scripts/Excel_Output_Helpers.R")
dir.create(dirname(analytic_out_path), recursive = TRUE, showWarnings = FALSE)
write_formatted_workbook(list(`Analytic Dataset` = data_MD4),
                         path           = analytic_out_path,
                         format_numbers = FALSE)

message("Analytic dataset written to: ", analytic_out_path, " (r = ", within_r, ")")
message(paste("Rows:", nrow(data_MD4), "| Columns:", ncol(data_MD4)))

#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# END OF SCRIPT ####
# NOTE: Meat_Analytic_Dataset.xlsx is the sole input for Analysis_Meat_SRMA.R
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

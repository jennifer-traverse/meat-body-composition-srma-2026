#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# SUBGROUP HEAT MAPS (MANUSCRIPT FIGURE 7 AND ADDITIONAL FILE 3)
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 13 Nov 2026
#
# RUN ORDER: after Analysis_Meat_SRMA.R (reads one run's results workbook).
#
# PURPOSE: rebuilds the subgroup heat map table (manuscript Figure 7), which
# was made in Tableau, from the analysis output, so it updates with every run
# (Jenn Peregoy, 13 Nov 2026). Layout follows the Tableau version: one column
# per outcome with k of 6 or more, the overall estimate on top, then one band
# per subgroup variable. Each cell shows "estimate (k)" and the 95% CI; a star
# marks an interval that excludes zero. Fill colour = direction of the
# estimate and whether its 95% CI excludes zero; grey = estimate of 0.00.
#   - Figure 7: the 11 subgroup variables in the submitted figure, plus BMI
#     category, which the Results text reports (Jenn Peregoy, 13 Nov 2026).
#   - Additional File 3: the actual-energy-balance subgroups, labeled
#     exploratory (decided by Jenn Peregoy, 6 Nov 2026).
# This is a table, not a forest plot, so rows keep the subgroup order below
# rather than being ordered by effect size.
#
# INPUT:  output/results/<newest run>/Model output/All_Results.xlsx
#         (sheets Overall and Subgroup_Influence). Set results_run to pin a run.
# OUTPUT: figures/ (git-ignored; regenerated on demand)
#   Figure7_Subgroup_Heat_Map.png (300 dpi) and .pdf
#   AF3_Actual_Energy_Balance_Heat_Map.png (300 dpi) and .pdf
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Commit to the 'internal' branch when you finish.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 0. SET WORKING DIRECTORY AND PACKAGES ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Project folder. Skipped if it does not exist (for example on another
# computer); then open the .Rproj first so the working directory is right.
project_dir <- "/Users/jenniferperegoy/Library/CloudStorage/OneDrive-SharedLibraries-TraverseScience,Inc/Internal - Documents/Projects/2024-02 Meat SRMA/Database/Meat SRMA"
if (dir.exists(project_dir)) setwd(project_dir)

# Packages used here. Every dplyr verb is written as dplyr::verb() because
# Hmisc (loaded by other scripts in the same session) masks summarize().
library(dplyr)
library(readxl)
library(tibble)
library(ggplot2)
library(tidyr)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1. SETTINGS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 1a. Which run ####
# NULL = the newest run folder in output/results/ (the same rule as Summary
# Forest Plots.R). To pin a run, give its folder name, e.g. "20261112-1604".
results_run <- NULL
if (is.null(results_run)) {
  runs <- sort(list.dirs("output/results", recursive = FALSE, full.names = FALSE))
  runs <- runs[file.exists(file.path("output/results", runs, "Model output", "All_Results.xlsx"))]
  if (!length(runs)) stop("No results workbook in output/results/. Run Analysis_Meat_SRMA.R first.")
  results_run <- tail(runs, 1)
}
results_file <- file.path("output/results", results_run, "Model output", "All_Results.xlsx")
message("Subgroup heat maps use run: ", results_run)

out_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE)

## 1b. Columns: outcomes with k of 6 or more, in the Tableau order ####
# Names on the left must match the Outcome column of All_Results.xlsx.
outcome_cols <- c("Body weight"         = "Body weight\n(kg)",
                  "BMI"                 = "BMI\n(kg/m²)",
                  "Body fat"            = "Body fat\n(%)",
                  "Body fat mass"       = "Body fat mass\n(kg)",
                  "Body lean mass"      = "Body lean mass\n(kg)",
                  "Waist circumference" = "Waist\ncircumference\n(cm)")

## 1c. Row bands for Figure 7: subgroup variable, band label, level labels ####
# Level labels map the coded levels in the results workbook to display text,
# in display order (top to bottom).
fig7_bands <- list(
  list(var = "protein_matched", band = "Treatment type",
       levels = c("High vs. low protein" = "High vs. low protein",
                  "Protein-matched"      = "Protein-matched")),
  list(var = "lean", band = "Meat leanness",
       levels = c("Lean" = "Lean", "Not lean/NS" = "Not lean/NS")),
  list(var = "meat_type", band = "Meat type",
       levels = c("beef" = "Beef", "mixed" = "Mixed", "pork" = "Pork")),
  list(var = "energy_balance_grp", band = "Energy balance,\nbetween arms",
       levels = c("Isocaloric" = "Isocaloric", "No intent" = "No intent")),
  list(var = "energy_balance_subjects", band = "Intended\nenergy state",
       levels = c("No intent" = "No intent", "Maint" = "Maintenance", "WL" = "Weight loss")),
  list(var = "lov", band = "Comparator\nLOV",
       levels = c("No" = "No", "Yes" = "Yes")),
  # Added 30 Nov 2026 (Jenn): the subgroup was run but not shown. "Yes" means
  # red meat was part of the background diet in both arms.
  list(var = "bckgrd_redmeat", band = "Background\nred meat",
       levels = c("No" = "No", "Yes" = "Yes")),
  list(var = "duration", band = "Study\nduration",
       levels = c("4+ months" = "4+ months", "<4 months" = "<4 months")),
  list(var = "age_status", band = "Age",
       levels = c("Seniors" = "Seniors", "Mixed" = "Mixed")),
  list(var = "anyexercise", band = "Exercise",
       levels = c("No" = "No", "Yes" = "Yes")),
  # Sex groups follow Figure 2B (changed 1 Dec 2026): more than 60% women,
  # 40% to 60%, less than 40%. Balanced and Not reported have one trial each
  # for every outcome, so those rows are blank and dropped.
  list(var = "sex3", band = "Sex",
       levels = c("Mostly female" = "Mostly female", "Balanced" = "Balanced",
                  "Mostly male" = "Mostly male", "Not reported" = "Not reported")),
  list(var = "obesity", band = "BMI\ncategory",
       levels = c("Pre-obese" = "Pre-obese", "Obese" = "Obese")),
  list(var = "region", band = "Region",
       levels = c("Australia" = "Australia", "USA" = "USA", "Other" = "Other"))
)

## 1d. Row bands for the Additional File 3 heat map (exploratory) ####
af3_bands <- list(
  list(var = "actual_EB_grp", band = "Achieved energy\nbalance",
       levels = c("Hypocaloric" = "Hypocaloric", "Isocaloric" = "Isocaloric",
                  "Hypercaloric" = "Hypercaloric")),
  list(var = "actual_EB_grp2", band = "Achieved energy\nmatching",
       levels = c("Isocaloric" = "Isocaloric", "Not energy matched" = "Not energy matched")),
  # "No intent" trials had no energy target, so their achieved energy state was
  # never classified. Shown as "No energy target" (Jenn, 17 Nov 2026); the coded
  # value in the data stays "No intent". The AF3 legend explains the row.
  list(var = "actual_EB_subjects", band = "Achieved\nenergy state",
       levels = c("No intent" = "No energy target", "Weight maintenance" = "Weight maintenance",
                  "Weight loss" = "Weight loss", "Phased (WL/WM)" = "Phased (WL/WM)"))
)

## 1e. Minimum k for a cell ####
# Cells with fewer than 2 trials are left blank (a single trial is not a
# pooled estimate). A row whose cells are all blank is dropped.
k_min <- 2

## 1f. Fill colours, as in the leave-one-out heat map (Supplementary Figure 2) ####
heat_fill <- c("Negative, yes" = "#C0502A", "Negative, no" = "#FDC68C",
               "Null"          = "#D9D9D9",
               "Positive, no"  = "#BCDDF0", "Positive, yes" = "#2C7BB6")


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2. READ THE RESULTS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Overall pooled estimates (top row, "All")
overall <- readxl::read_excel(results_file, sheet = "Overall") %>%
  dplyr::select(Outcome, k, Effect, CI_Lower, CI_Upper, P.random)

# Subgroup estimates (Analysis_Type "Subgroup"; leave-one-out rows are excluded)
subgroups <- readxl::read_excel(results_file, sheet = "Subgroup_Influence") %>%
  dplyr::filter(Analysis_Type == "Subgroup") %>%
  dplyr::select(Outcome, Subgroup_Var, Subgroup_Level, k, Effect, CI_Lower, CI_Upper, P.random)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 3. BUILD THE TABLE OF CELLS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## heat_cells: one row per band x level x outcome, with fill and text ####
# include_main = TRUE adds the overall estimate as the top band ("Main").
heat_cells <- function(bands, include_main) {

  # Subgroup rows for the requested variables, with display labels
  sub <- dplyr::bind_rows(lapply(bands, function(b) {
    subgroups %>%
      dplyr::filter(Subgroup_Var == b$var, Subgroup_Level %in% names(b$levels)) %>%
      dplyr::mutate(Band = b$band,
                    Row  = unname(b$levels[Subgroup_Level]),
                    Row_order = match(Subgroup_Level, names(b$levels)))
  }))

  # Stop if a level in the settings is not in the results (a typo or a
  # renamed level would otherwise drop a row without warning)
  for (b in bands) {
    found <- unique(sub$Subgroup_Level[sub$Subgroup_Var == b$var])
    if (!length(found)) stop("Subgroup variable not found in the results: ", b$var)
    extra <- setdiff(unique(subgroups$Subgroup_Level[subgroups$Subgroup_Var == b$var]), names(b$levels))
    if (length(extra)) stop("Level(s) of ", b$var, " missing from the settings: ",
                            paste(extra, collapse = ", "))
  }

  # Overall row on top, when asked
  main <- if (include_main) {
    overall %>% dplyr::mutate(Band = "Main", Row = "All", Row_order = 1)
  } else NULL

  band_levels <- c(if (include_main) "Main", vapply(bands, `[[`, character(1), "band"))

  dplyr::bind_rows(main, sub) %>%
    dplyr::filter(Outcome %in% names(outcome_cols), k >= k_min) %>%
    dplyr::mutate(
      Excl  = CI_Lower > 0 | CI_Upper < 0,
      # Fill: direction x whether the CI excludes zero; grey when the
      # estimate rounds to 0.00
      Fill  = dplyr::case_when(
        round(Effect, 2) == 0 ~ "Null",
        Effect < 0 ~ paste0("Negative, ", ifelse(Excl, "yes", "no")),
        TRUE       ~ paste0("Positive, ", ifelse(Excl, "yes", "no"))),
      Fill  = factor(Fill, levels = names(heat_fill)),
      # Cell text: estimate (star if the CI excludes zero), k, then the CI.
      # Plain hyphens, as in the forest plots.
      Label = paste0(sprintf("%.2f", Effect), ifelse(Excl, "*", ""), " (", k, ")\n",
                     "[", sprintf("%.2f", CI_Lower), ", ", sprintf("%.2f", CI_Upper), "]"),
      Col   = factor(outcome_cols[Outcome], levels = outcome_cols),
      Band  = factor(Band, levels = band_levels),
      Text_col = ifelse(Fill %in% c("Negative, yes", "Positive, yes"), "white", "gray10")
    ) %>%
    # Row key unique across bands ("No" appears under both LOV and Exercise),
    # ordered by band, then by the level order in the settings. ggplot draws
    # y upward, so the levels are reversed. Only the level label is shown.
    dplyr::mutate(Key = paste(Band, Row, sep = "||")) %>%
    dplyr::arrange(Band, Row_order) %>%
    dplyr::mutate(Key = factor(Key, levels = rev(unique(Key))))
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 4. DRAW ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## draw_heat: tiles with text, grouped by alternating grey bands ####
# Layout chosen by Jenn Peregoy, 13 Nov 2026 (option C): every second
# subgroup variable sits on a light grey band, a thin rule separates the
# variables, and each variable's name is at the top of its rows. The plot is
# drawn on plain x-y coordinates (outcome columns at x = 1 to 6, rows stacked
# from the top) so the bands, rules, and labels can span the whole width.
# Blank cells (fewer than 2 trials) get a white tile, so a blank never looks
# like the grey "Null" fill (an estimate of 0.00).
draw_heat <- function(cells, title) {

  # Row positions: one unit per subgroup level, top to bottom, with a small
  # gap between variables (y is reversed when drawn)
  gap  <- 0.15
  rows <- cells %>%
    dplyr::distinct(Band, Row, Row_order) %>%
    dplyr::arrange(Band, Row_order) %>%
    dplyr::mutate(band_i = as.integer(droplevels(Band)))
  rows$y <- NA_real_
  y_now <- 0
  for (i in seq_len(nrow(rows))) {
    if (i > 1 && rows$band_i[i] != rows$band_i[i - 1]) y_now <- y_now + gap
    rows$y[i] <- y_now + 0.5
    y_now <- y_now + 1
  }

  # One extent per variable: top and bottom of its rows, and its label row
  bands <- rows %>%
    dplyr::group_by(Band, band_i) %>%
    dplyr::summarise(y0 = min(y) - 0.5 - gap / 2, y1 = max(y) + 0.5 + gap / 2,
                     y_label = min(y), .groups = "drop")

  # Cells with their positions; every row x outcome without a cell is blank
  ncol <- length(outcome_cols)
  d <- cells %>%
    dplyr::inner_join(rows %>% dplyr::select(Band, Row, y), by = c("Band", "Row")) %>%
    dplyr::mutate(x = as.integer(Col))
  blanks <- tidyr::expand_grid(rows %>% dplyr::select(Band, Row, y), x = seq_len(ncol)) %>%
    dplyr::anti_join(d, by = c("Band", "Row", "x"))

  # Horizontal layout: band labels from x_band, level labels end at x_level
  x_band  <- -2.15
  x_level <- 0.42
  x_right <- ncol + 0.5
  heads   <- tibble::tibble(x = seq_len(ncol), lab = unname(outcome_cols))

  ggplot2::ggplot() +
    # Light grey band behind every second variable, across labels and cells
    ggplot2::geom_rect(data = dplyr::filter(bands, band_i %% 2 == 0),
                       ggplot2::aes(xmin = x_band - 0.05, xmax = x_right, ymin = y0, ymax = y1),
                       fill = "gray93") +
    # White tiles for blank cells, then the result tiles
    ggplot2::geom_tile(data = blanks, ggplot2::aes(x = x, y = y),
                       fill = "white", color = "white", linewidth = 0.8, width = 1, height = 1) +
    # show.legend = TRUE keeps a colour key for every category, including ones
    # no cell uses (ggplot2 3.5+ otherwise leaves those keys blank)
    ggplot2::geom_tile(data = d, ggplot2::aes(x = x, y = y, fill = Fill),
                       color = "white", linewidth = 0.8, width = 1, height = 1,
                       show.legend = TRUE) +
    ggplot2::geom_text(data = d, ggplot2::aes(x = x, y = y, label = Label, color = Text_col),
                       size = 2.5, lineheight = 0.95) +
    # Thin rule above each variable
    ggplot2::geom_segment(data = bands, ggplot2::aes(x = x_band - 0.05, xend = x_right, y = y0, yend = y0),
                          color = "gray55", linewidth = 0.3) +
    # Variable name at the top of its rows; level names right-aligned
    ggplot2::geom_text(data = bands, ggplot2::aes(x = x_band, y = y_label, label = Band),
                       hjust = 0, vjust = 0.5, fontface = "bold", size = 3, lineheight = 0.9,
                       color = "gray10") +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = x_level, y = y, label = Row),
                       hjust = 1, size = 3, color = "gray15") +
    # Outcome column headings above the first row
    ggplot2::geom_text(data = heads, ggplot2::aes(x = x, y = -0.35, label = lab),
                       vjust = 0, size = 3, lineheight = 0.9, color = "gray15") +
    ggplot2::scale_fill_manual(values = heat_fill, drop = FALSE,
                               name = "Direction, 95% CI excludes 0:") +
    ggplot2::scale_color_identity() +
    # Legend title above the keys so the whole legend fits the page width
    ggplot2::guides(fill = ggplot2::guide_legend(title.position = "top", nrow = 1)) +
    ggplot2::scale_y_reverse(expand = ggplot2::expansion(add = c(0.2, 1.4))) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.05)) +
    ggplot2::coord_cartesian(xlim = c(x_band - 0.05, x_right), clip = "off") +
    ggplot2::labs(title = title) +
    ggplot2::theme_void(base_size = 9.5) +
    ggplot2::theme(legend.position     = "bottom",
                   legend.title        = ggplot2::element_text(size = 8.5),
                   legend.text         = ggplot2::element_text(size = 8.5),
                   plot.title          = ggplot2::element_text(size = 12, margin = ggplot2::margin(b = 4)),
                   plot.title.position = "plot",
                   plot.background     = ggplot2::element_rect(fill = "white", color = NA),
                   plot.margin         = ggplot2::margin(10, 10, 10, 10))
}

## 4a. Figure 7 ####
fig7_cells <- heat_cells(fig7_bands, include_main = TRUE)
p7 <- draw_heat(fig7_cells, "Subgroup heat map")
ggplot2::ggsave(file.path(out_dir, "Figure7_Subgroup_Heat_Map.png"), p7,
                width = 8.5, height = 11, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(out_dir, "Figure7_Subgroup_Heat_Map.pdf"), p7,
                width = 8.5, height = 11)

## 4b. Additional File 3: actual-energy-balance subgroups (exploratory) ####
af3_cells <- heat_cells(af3_bands, include_main = TRUE)
p_af3 <- draw_heat(af3_cells, "Exploratory subgroups by achieved energy balance")
ggplot2::ggsave(file.path(out_dir, "AF3_Actual_Energy_Balance_Heat_Map.png"), p_af3,
                width = 8.5, height = 5.5, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(out_dir, "AF3_Actual_Energy_Balance_Heat_Map.pdf"), p_af3,
                width = 8.5, height = 5.5)

message("Wrote Figure 7 and the Additional File 3 heat map to ", normalizePath(out_dir))


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# END OF SCRIPT ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

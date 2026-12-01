#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# RISK-OF-BIAS FIGURES
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 19 Nov 2026 (R1 risk of bias re-audit applied, RoB 2 and ROBINS-I)
#
# RUN ORDER: standalone (does not need the analysis scripts).
#
# PURPOSE: publication risk-of-bias figures.
#   (1) RoB2_figure_combined (manuscript Figure 5): Panel A per-study traffic
#       light for the 14 randomized trial reports; Panel B domain summary bar.
#   (2) ROBINS-I_Yamashita1998_traffic_light (Additional File 3): the one
#       non-randomized trial. Yamashita 1998 IS pooled in the meta-analysis.
#
# INPUT:  ../Meat BW database.xlsx (master, read-only)
#           RoB 2.0 ratings: 'Review Data' sheet (the source of truth;
#           D1 = worse of D1a and D1b)
#           ROBINS-I: 'ROBINS-I Yamashita 1998' sheet
#         Public release falls back to data/Meat_Extraction_Database.xlsx.
#         ../Meat_RoB_Reaudit_R1.xlsx: revised RoB 2 ratings from the R1
#           re-audit (Reviewer 1, R1.4), applied in memory by
#           scripts/RoB_Reaudit_Helpers.R (added 19 Nov 2026). Internal
#           only: the public extraction database already holds the revised
#           ratings, so the public release skips this step.
# OUTPUT: output/RoB figures/ (PNG at 300 dpi and vector PDF)
#
#         ROBINS-I: 'ROBINS-I Yamashita 1998' sheet, revised in memory by
#           apply_robins_reaudit() (same helper script; 19 Nov 2026).
# Colors: Low #39A845, Some concerns #F2C500, High #D7301F.
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Commit to the 'internal' branch when you finish.
# Section headers appear in the outline (Cmd+Shift+O). Dividers use #~#~ so
# they do not create 'Untitled' outline entries.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


Install_And_Load <- function(packages) {
   k <- packages[!(packages %in% installed.packages()[,"Package"])]
   if (length(k)) install.packages(k, repos = 'https://cran.rstudio.com/')
   for (package_name in packages)
      library(package_name, character.only = TRUE, quietly = TRUE)
}
Install_And_Load(c("readxl", "dplyr", "tidyr", "ggplot2", "scales", "patchwork", "stringr",
                   "purrr", "tibble"))

## Paths ####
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
input_file <- db_path
outdir     <- "output/RoB figures"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

save_fig <- function(plot, name, width, height) {
   ggplot2::ggsave(file.path(outdir, paste0(name, ".png")),
                   plot, width = width, height = height, dpi = 300, bg = "white")
   ggplot2::ggsave(file.path(outdir, paste0(name, ".pdf")),
                   plot, width = width, height = height)
   message("Saved: ", name, " (.png/.pdf)")
}

## Panel helpers ####
# Per-study traffic light. df = Study + domain columns (last = Overall, shaded).
traffic_light <- function(df, dom_order, colors, symbols,
                          title = NULL, subtitle = NULL, caption = NULL,
                          legend = "right") {
   long <- df %>%
      tidyr::pivot_longer(-Study, names_to = "Domain", values_to = "Judgment") %>%
      dplyr::mutate(
         Domain    = factor(Domain, levels = dom_order),
         Study     = factor(Study, levels = rev(sort(unique(df$Study)))),
         Judgment = factor(Judgment, levels = names(colors)),
         sym       = symbols[as.character(Judgment)])
   ggplot2::ggplot(long, ggplot2::aes(Domain, Study)) +
      ggplot2::annotate("rect",
                        xmin = length(dom_order) - 0.5, xmax = length(dom_order) + 0.5,
                        ymin = 0.4, ymax = nlevels(long$Study) + 0.6, fill = "gray90") +
      # show.legend = TRUE (1 Dec 2026): ggplot2 3.5+ otherwise drops the legend
      # swatch for any rating no study received (ROBINS-I "Critical" and "No
      # information" showed as labels with no colour key). Same fix as the heat
      # maps (commit b6a29d1).
      ggplot2::geom_point(ggplot2::aes(fill = Judgment),
                          shape = 21, size = 9, stroke = 0.5, color = "gray25",
                          show.legend = TRUE) +
      ggplot2::geom_text(ggplot2::aes(label = sym), size = 5, fontface = "bold") +
      ggplot2::scale_fill_manual(values = colors, drop = FALSE, name = "Risk of bias") +
      ggplot2::scale_x_discrete(position = "top", expand = ggplot2::expansion(add = 0.5)) +
      # Declare the y-axis discrete explicitly. The background rectangle above uses
      # numeric limits, and ggplot2 versions before 3.5 otherwise treat y as continuous.
      ggplot2::scale_y_discrete() +
      ggplot2::labs(title = title, subtitle = subtitle, x = NULL, y = NULL, caption = caption) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
         panel.grid      = ggplot2::element_blank(),
         axis.text.x.top = ggplot2::element_text(face = "bold"),
         axis.text.y     = ggplot2::element_text(hjust = 1),
         plot.caption    = ggplot2::element_text(hjust = 0, size = 9, color = "gray30"),
         legend.position = legend)
}

# Stacked domain summary bar (% of trials per judgment), Low->High left to right.
# % labels are drawn at the center of each non-zero segment.
summary_bar <- function(df, domain_cols, domain_labels, colors,
                        subtitle = NULL, legend = "bottom") {
   summ <- df %>%
      dplyr::select(dplyr::all_of(domain_cols)) %>%
      tidyr::pivot_longer(dplyr::everything(), names_to = "Domain", values_to = "J") %>%
      dplyr::mutate(J = factor(J, levels = names(colors))) %>%
      dplyr::count(Domain, J, .drop = FALSE) %>%
      dplyr::group_by(Domain) %>% dplyr::mutate(prop = n / sum(n)) %>% dplyr::ungroup() %>%
      dplyr::mutate(Domain = factor(Domain, levels = rev(domain_cols)))
   ggplot2::ggplot(summ, ggplot2::aes(prop, Domain, fill = J)) +
      ggplot2::geom_col(width = 0.7, color = "gray25", linewidth = 0.3,
                        position = ggplot2::position_stack(reverse = TRUE)) +
      ggplot2::geom_text(ggplot2::aes(label = dplyr::if_else(prop > 0,
                                                             scales::percent(prop, accuracy = 1), "")),
                         position = ggplot2::position_stack(reverse = TRUE, vjust = 0.5),
                         size = 3.5, fontface = "bold", color = "gray10") +
      ggplot2::scale_fill_manual(values = colors, drop = FALSE, name = "Risk of bias") +
      ggplot2::scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
      ggplot2::scale_y_discrete(labels = domain_labels) +
      ggplot2::labs(x = "Proportion of trials", y = NULL, subtitle = subtitle) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                     legend.position = legend)
}

#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1) RoB 2.0: single paneled figure for the 14 randomized trial reports ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
rr <- read_excel(input_file, sheet = "Review Data")

# Apply the R1 risk of bias re-audit (Reviewer 1, R1.4; 19 Nov 2026). The
# revised ratings replace the master's ratings in memory only; the master is
# never changed. The helper prints every rating that changed. Scope, the single
# rater, and the overall-rating rule are documented in the helper's header.
source("scripts/RoB_Reaudit_Helpers.R")
rr <- apply_rob_reaudit(rr, find_rob_reaudit_file())

# Collapse the cluster sub-domains (D1a randomization + D1b timing of recruitment)
# into a single D1 = worst of the two ratings.
rob2_levels <- c("Low", "Some concerns", "High")
worst_rob <- function(...) {
   v <- c(...); v <- v[v %in% rob2_levels]
   if (!length(v)) NA_character_ else rob2_levels[max(match(v, rob2_levels))]
}

rob2 <- rr %>%
   # the 14 assessed RCTs: RoB 2.0 with a real overall rating
   # (drops Yamashita's "N/a" and screened-out studies with blank RoB)
   filter(`RoB tool` == "RoB 2.0", `Overall RoB` %in% rob2_levels) %>%
   rowwise() %>%
   mutate(D1 = worst_rob(`D1a, randomization`,
                         `D1b, timing of recruitment (cluster)`)) %>%
   ungroup() %>%
   transmute(
      Study   = Citation,
      D1      = D1,
      D2      = `D2, deviations from intended intervention`,
      D3      = `D3, missing outcome data`,
      D4      = `D4, measurement of the outcome`,
      D5      = `D5, selection of the reported result`,
      Overall = `Overall RoB`) %>%
   distinct() %>%                                            # one row per study (Review sheet has several rows/study)
   arrange(Study)

cat("\nRoB 2.0 table (", nrow(rob2), " trials):\n", sep = ""); print(as.data.frame(rob2))

rob2_colors <- c("Low" = "#39A845", "Some concerns" = "#F2C500", "High" = "#D7301F")
rob2_symbols <- c("Low" = "+",        "Some concerns" = "−",      "High" = "×")
rob2_dlabs <- c(
   D1 = "D1: Randomization process",
   D2 = "D2: Deviations from intended interventions",
   D3 = "D3: Missing outcome data",
   D4 = "D4: Measurement of the outcome",
   D5 = "D5: Selection of the reported result")

# Panel A: traffic light (shared legend lives on Panel B, so legend = "none")
panel_A <- traffic_light(rob2, c("D1","D2","D3","D4","D5","Overall"),
                         rob2_colors, rob2_symbols,
                         subtitle = "Per-study domain judgments", legend = "none")

# Panel B: domain summary bar (carries the shared legend at the bottom)
panel_B <- summary_bar(rob2, c("D1","D2","D3","D4","D5"), rob2_dlabs,
                       rob2_colors, subtitle = "Distribution across trials",
                       legend = "bottom")

# Single paneled publication figure with bold corner panel tags (A, B)
rob2_combined <- panel_A / panel_B +
   patchwork::plot_layout(heights = c(2.2, 1)) +
   patchwork::plot_annotation(
      title      = "Risk of bias of included randomized trials (RoB 2.0)",
      tag_levels = "A",
      theme      = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 15))) &
   ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold", size = 18))

save_fig(rob2_combined, "RoB2_figure_combined", width = 9, height = 11)

#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2) ROBINS-I: Yamashita 1998 (non-randomized; pooled in the meta-analysis) ####
#    Ratings are read from the master "ROBINS-I Yamashita 1998" sheet, then the
#    R1 re-audit (19 Nov 2026) is applied in memory by apply_robins_reaudit()
#    in scripts/RoB_Reaudit_Helpers.R: it adds the seventh domain (deviations
#    from intended interventions, never rated in the master) and re-rates
#    missing data from Low to Moderate. The master is not changed.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# Read the master sheet (read-only), then apply the documented re-audit.
# The result is one row: Study, D1 to D7 in ROBINS-I order, and Overall.
robins <- apply_robins_reaudit(read_robins_master(input_file))

robins_colors <- c("Low" = "#39A845", "Moderate" = "#F2C500",
                    "Serious" = "#D7301F", "Critical" = "#7F0000",
                    "No information" = "#9E9E9E")
robins_symbols <- c("Low" = "+", "Moderate" = "−", "Serious" = "×",
                    "Critical" = "×", "No information" = "?")
# Domain key, built from the ROBINS-I domain order in the helper script
robins_key <- paste(paste0("D", seq_along(robins_domain_order), ": ",
                           robins_domain_order), collapse = "\n")

tl_robins <- traffic_light(
   robins, dom_order = c(paste0("D", seq_along(robins_domain_order)), "Overall"),
   robins_colors, robins_symbols,
   title   = "Risk of bias (ROBINS-I): Yamashita 1998 (non-randomized)",
   caption = robins_key, legend = "right")
save_fig(tl_robins, "ROBINS-I_Yamashita1998_traffic_light", width = 8, height = 3.5)

message("\nDone. Figures written to: ", normalizePath(outdir))

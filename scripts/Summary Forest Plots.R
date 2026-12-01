#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# SUMMARY FOREST PLOTS
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 16 Nov 2026 (figure footers reworded to match the manuscript)
#
# RUN ORDER: after Analysis_Meat_SRMA.R (reads one run's results workbook).
#
# PURPOSE: summary forest plots of pooled effects.
#   - forest_plot_treatment (manuscript Figure 6): overall and by treatment
#     type (protein-matched vs. high vs. low protein)
#   - Overall_Summary_Fplot: overall estimates only
#   - forest_plot_exercise: by exercise component
#
# INPUT:  output/results/<run>/Model output/All_Results.xlsx. Uses the most
#         recent run automatically; set results_run to pin a specific run.
# OUTPUT: figures/ (PNG and PDF)
#
# HOW TO RUN: open Database/Meat SRMA/Meat SRMA.Rproj in RStudio, open this
# script, and click Source. Commit to the 'internal' branch when you finish.
# Section headers appear in the outline (Cmd+Shift+O). Dividers use #~#~ so
# they do not create 'Untitled' outline entries.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


# Load packages and read in the data ####
Install_And_Load <- function(packages) {
   k <- packages[!(packages %in% installed.packages()[,"Package"])];
   if(length(k))
   {install.packages(k, repos='https://cran.rstudio.com/');}
   
   for(package_name in packages)
   {library(package_name,character.only=TRUE, quietly = TRUE);}
}

Install_And_Load(c("RColorBrewer", "tidyverse","ggplot2","readxl", "ggfittext", 
                   "ggpubr", "ggrepel", "ggtext","ggthemes",  "grid", "gridExtra", "gtable", 
                   "vcd","cowplot","ggExtra","viridis","stringr","meta","metafor", "pwr","writexl", 
                   "dplyr", "furniture", "data.table", "psych", "skimr", "gtsummary", "kableExtra", 
                   "magick","multcomp",  "webshot2", "gmodels", "corrplot", "Hmisc", "purrr", "knitr", 
                   "flextable", "scales", "magick" , "dmetar", "janitor", "patchwork", "ggsci"))

if (!require("remotes")) {
   install.packages("remotes")
}

# NEJM Color Palette
show_col(pal_nejm("default")(8))
show_col(pal_nejm("default", alpha = 0.6)(8))


## Read in the data ####
# Figures are written to figures/ (git-ignored; regenerated on demand)
dir.create("figures", showWarnings = FALSE)
# Which analysis run to plot. By default, the most recent run that has a results
# workbook (run folders are named YYYYMMDD-HHMM, so the newest sorts last).
# To reproduce a specific run, set results_run, e.g. results_run <- "20261021-0930".
results_run <- NULL

if (is.null(results_run)) {
  run_files <- list.files("output/results", pattern = "^All_Results\\.xlsx$",
                          recursive = TRUE, full.names = TRUE)
  run_files <- run_files[grepl("/Model output/All_Results\\.xlsx$", run_files)]
  if (!length(run_files)) {
    stop("No output/results/<run>/Model output/All_Results.xlsx found. ",
         "Run Analysis_Meat_SRMA.R first.")
  }
  results_file <- sort(run_files, decreasing = TRUE)[1]
} else {
  results_file <- file.path("output/results", results_run, "Model output", "All_Results.xlsx")
}
message("Summary forest plots use: ", results_file)

# Read the pooled (Overall) and subgroup/leave-one-out (Subgroup_Influence) sheets
data_calc_subgroup <- read_excel(results_file, sheet = "Subgroup_Influence", col_names = TRUE)
data_calc_overall  <- read_excel(results_file, sheet = "Overall",            col_names = TRUE)

# Standardize column names (lower snake_case)
data_calc_overall  <- data_calc_overall  %>% clean_names()
data_calc_subgroup <- data_calc_subgroup %>% clean_names()

names(data_calc_overall)
names(data_calc_subgroup)
#names(data_pct_overall)
#names(data_pct_subgroup)


df_sub <- data_calc_subgroup %>%
   filter(outcome %in% c("BMI", "Body fat", "Body fat mass", "Body lean mass", "Body weight", "Waist circumference"),
          analysis_type == "Subgroup") %>%
   mutate(subgroup = subgroup_level,
      md       = effect,
      lower    = ci_lower,
      upper    = ci_upper,
      sig      = (ci_lower > 0 | ci_upper < 0),
      row_type = "subgroup")

df_overall <- data_calc_overall %>%
   filter(outcome %in% c("BMI", "Body fat", "Body fat mass", "Body lean mass", "Body weight", "Waist circumference",
                         "Central adiposity", "Hip circumference", "Waist-hip ratio", "Thigh muscle cross-sectional area",
                         "Thigh muscle density", "Bone mineral density")) %>%
   mutate(subgroup = "Overall",
      md       = effect,
      lower    = ci_lower,
      upper    = ci_upper,
      sig      = (ci_lower > 0 | ci_upper < 0),
      row_type = "overall")

# Create labels with units for each outcome
outcome_labels <- tibble::tribble(
   ~outcome,                          ~outcome_label,
   "Body weight",                     "Body weight (kg)",
   "Body fat mass",                   "Body fat mass (kg)",
   "Body lean mass",                  "Body lean mass (kg)",
   "Body fat",                        "Body fat (%)",
   "BMI",                             "BMI (kg/m²)",
   "Waist circumference",             "Waist circumference (cm)",
   "Central adiposity",               "Central adiposity (SMD)",
   "Hip circumference",               "Hip circumference (cm)",
   "Waist-hip ratio",                 "Waist-hip ratio",
   "Thigh muscle cross-sectional area", "Thigh muscle CSA (% change)",
   "Thigh muscle density",            "Thigh muscle density (% change)",
   "Bone mineral density",            "Bone mineral density (SMD)")

df_overall <- df_overall %>% left_join(outcome_labels, by = "outcome")
label_vec <- setNames(outcome_labels$outcome_label, outcome_labels$outcome)

df_sub <- df_sub %>% left_join(outcome_labels, by = "outcome")


# Overall Summary Forest Plot ####
df <- data_calc_overall %>%
   filter(outcome %in% c("Body weight", "Body fat mass", "Body lean mass", "Body fat", "BMI", 
                         "Waist circumference", "Central adiposity", "Hip circumference",
                         "Waist-hip ratio",  "Thigh muscle cross-sectional area",
                         "Thigh muscle density", "Bone mineral density")) %>%
   mutate(md    = effect,
          lower = ci_lower,
          upper = ci_upper,
          i2_pct = i2*100) %>%
   mutate( outcome   = factor(outcome, levels = rev(c(
         "Body weight", "Body fat mass", "Body lean mass",
         "Body fat", "BMI", "Waist circumference",
         "Central adiposity", "Hip circumference",
         "Waist-hip ratio",  "Thigh muscle cross-sectional area",
         "Thigh muscle density", "Bone mineral density"))),
      y         = as.numeric(outcome),
      sig       = (ci_lower > 0 | ci_upper < 0),
      ci_half   = (upper - lower) / 2,
      precision = 1 / ci_half,
      lo_plot   = pmax(lower, -2.5 + 0.05),
      hi_plot   = pmin(upper,  2.5 - 0.05),
      lo_trunc  = lower < -2.5,
      hi_trunc  = upper >  2.5,
      md_plot   = pmax(pmin(md, 2.45), -2.45),
      est_label = paste0(
         sprintf("%.2f", md),
         " [", sprintf("%.2f", lower), ", ", sprintf("%.2f", upper), "]"),
      k_label  = as.character(k),
      i2_label = paste0(sprintf("%.1f", i2_pct), "%"))

arrows_lo <- df %>% filter(lo_trunc)
arrows_hi <- df %>% filter(hi_trunc)
n         <- nlevels(df$outcome)
y_labels  <- levels(df$outcome)

# ── 1. Forest plot ────────────────────────────────────────────────────────────
p_forest <- ggplot(df, aes(y = y)) +
   
   geom_vline(xintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.5) +
   
   geom_segment(
      aes(x = lo_plot, xend = hi_plot, yend = y),
      color = "#8E44AD", linewidth = 0.8) +
   
   geom_segment(
      data = arrows_lo,
      aes(x = lo_plot + 0.2, xend = lo_plot, yend = y),
      color = "#8E44AD",
      arrow = arrow(length = unit(0.15, "cm"), type = "closed"), linewidth = 0.8) +
   
   geom_segment(
      data = arrows_hi,
      aes(x = hi_plot - 0.2, xend = hi_plot, yend = y),
      color = "#8E44AD",
      arrow = arrow(length = unit(0.15, "cm"), type = "closed"), linewidth = 0.8) +
   
   # Non-significant: open diamond (23)
   geom_point(data = df %>% filter(!sig),
      aes(x = md_plot),
      shape = 23, size = 3.1, color = "#8E44AD", fill = "#8E44AD", stroke = 0.8) +
   # Significant: filled circle (21)
   geom_point(data = df %>% filter(sig),
      aes(x = md_plot),
      shape = 21, size = 3.1, color = "black", fill = "black", stroke = 0.5) +
   
   scale_x_continuous(
      limits = c(-2.5, 2.0), breaks = c(-2, -1, 0, 1, 2), oob = squish) +
   scale_y_continuous(
      limits = c(0.5, n + 1.2), breaks = 1:n,
      labels = label_vec[levels(df$outcome)],
      expand = c(0, 0)) +
   
   labs(title = "Summary Forest Plot of Body Composition Outcomes", x = NULL, y = NULL) +
   
   theme_minimal(base_size = 11) +
   theme(plot.title         = element_text(face = "bold", size = 13),
         panel.grid.major.y = element_blank(),
         panel.grid.minor   = element_blank(),
         panel.grid.major.x = element_line(color = "gray90"),
         axis.text.y        = element_text(size = 10),
         axis.text.x        = element_text(size = 10, color = "gray40"),
         legend.position    = "bottom",
         plot.margin        = margin(5, 5, 5, 5)) +
   
   # Manual legend for point shapes
   annotate("point", x = -2.4, y = 0.3, shape = 23, size = 3,
            color = "#8E44AD", fill = "white", stroke = 0.8) +
   annotate("point", x = -2.1, y = 0.3, shape = 16, size = 3, color = "#8E44AD") +
   annotate("text",  x = -1.95, y = 0.3, label = "Significant",
            hjust = 0, size = 2.8, color = "gray30") +
   annotate("text",  x = -2.35, y = 0.3, label = "Non-sig  ",
            hjust = 1, size = 2.8, color = "gray30")

# ── 2. Effect [95% CI] panel ──────────────────────────────────────────────────
p_est <- ggplot(df, aes(x = 0, y = y, label = est_label)) +
   coord_cartesian(clip = "off") +  # never crop a long label or its "*"
   geom_text(hjust = 0, size = 3.2, family = "sans", color = "gray20") +
   annotate("text", x = 0, y = n + 0.9, label = "Effect [95% CI]",
            hjust = 0, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = c(0.5, n + 1.2), expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 0, 5, 2))

# ── 3. k panel ────────────────────────────────────────────────────────────────
p_k <- ggplot(df, aes(x = 0.5, y = y, label = k_label)) +
   geom_text(hjust = 0.5, size = 3.2, family = "sans", color = "gray25") +
   annotate("text", x = 0.5, y = n + 0.9, label = "k",
            hjust = 0.5, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = c(0.5, n + 1.2), expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 0, 5, 0))

# ── 4. I² panel ───────────────────────────────────────────────────────────────
p_i2 <- ggplot(df, aes(x = 0.5, y = y, label = i2_label)) +
   geom_text(hjust = 0.5, size = 3.2, family = "sans", color = "gray25") +
   annotate("text", x = 0.5, y = n + 0.9, label = "I²",
            hjust = 0.5, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = c(0.5, n + 1.2), expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 5, 5, 4))

# ── 5. Combine ────────────────────────────────────────────────────────────────
combined <- p_forest + p_est + p_k + p_i2 +
   plot_layout(widths = c(3.5, 0.9, 0.2, 0.4)) +
   plot_annotation(
      # Caption wording matches the manuscript (16 Nov 2026): the Methods define
      # the figure marker as *p < 0.05; k counts trials; subgroups need 6+ trials.
      caption = paste0("Central adiposity and bone mineral density are standardized mean differences (SMD).\n",
                 "All other outcomes are mean differences. k = number of trials. Filled circles indicate p < 0.05."),
      theme   = theme(plot.caption = element_text(size = 8, color = "gray50", hjust = 0)))

print(combined)

# Save Plot 
ggsave(file.path("figures", "Overall_Summary_Fplot.png"),
       combined, width = 9, 
       height = 5, dpi = 600)

# PDF (vector format, no dpi needed)
ggsave(file.path("figures", "Overall_Summary_Fplot.pdf"),
       plot     = combined,
       width    = 9, height   = 5)


# Summary Forest Plot by Treatment Type ####
df_sub_treatment <- df_sub %>% filter(subgroup_var == "protein_matched")

outcomes_ordered <- rev(c("Body weight", "Body fat mass", "Body lean mass",
                          "Body fat", "Waist circumference", "BMI"))

outcome_labels <- tibble::tribble(
   ~outcome,                                    ~outcome_label,
   "Body weight",                               "Body weight (kg)",
   "Body fat mass",                             "Body fat mass (kg)",
   "Body lean mass",                            "Body lean mass (kg)",
   "Body fat",                                  "Body fat (%)",
   "Waist circumference",                       "Waist circumference (cm)",
   "BMI",                                       "BMI (kg/m²)",
   "Central adiposity",                         "Central adiposity (SMD)",
   "Hip circumference",                         "Hip circumference (cm)",
   "Waist-hip ratio",                           "Waist-hip ratio",
   "Bone mineral density",                      "Bone mineral density (SMD)",
   "Thigh muscle density",                      "Thigh muscle density (% change)",
   "Thigh muscle cross-sectional area",         "Thigh muscle CSA (% change)")

# Define remaining_outcomes before using it
remaining_outcomes <- rev(c(
   "Central adiposity",
   "Hip circumference",
   "Waist-hip ratio",
   "Thigh muscle cross-sectional area",
   "Thigh muscle density",
   "Bone mineral density"))
# Compute labels
outcome_labels_ordered   <- outcome_labels$outcome_label[match(outcomes_ordered,   outcome_labels$outcome)]
outcome_labels_remaining <- outcome_labels$outcome_label[match(remaining_outcomes, outcome_labels$outcome)]

all_rows              <- list()
group_label_y         <- numeric(length(outcomes_ordered))
group_label_y_remaining <- numeric(length(remaining_outcomes))
current_y             <- 1

# ── Remaining outcomes first (bottom of plot) ──
for (i in seq_along(remaining_outcomes)) {
   oc <- remaining_outcomes[i]
   ov <- df_overall %>% filter(outcome == oc) %>% mutate(y = current_y)
   group_label_y_remaining[i] <- current_y   # label on same row as point
   current_y <- current_y + 1.3              # just a small gap between rows
   all_rows <- c(all_rows, list(ov))
}

current_y <- current_y + 1  

# ── Subgroup outcomes on top ──
for (i in seq_along(outcomes_ordered)) {
   oc <- outcomes_ordered[i]
   
   hp <- df_sub_treatment %>%
      filter(outcome == oc, subgroup_level == "High vs. low protein") %>%
      mutate(y = current_y); current_y <- current_y + 1
   rm <- df_sub_treatment %>%
      filter(outcome == oc, subgroup_level == "Protein-matched") %>%
      mutate(y = current_y); current_y <- current_y + 1
   ov <- df_overall %>%
      filter(outcome == oc) %>%
      mutate(y = current_y); current_y <- current_y + 1
   
   group_label_y[i] <- current_y
   current_y <- current_y + 1.3
   all_rows <- c(all_rows, list(hp, rm, ov))
}

df <- bind_rows(all_rows) %>%
   dplyr::select(-outcome_label) %>%
   left_join(outcome_labels, by = "outcome") %>%
   mutate(
      ci_half   = (upper - lower) / 2,
      precision = 1 / ci_half,
      i2_pct    = i2*100,
      lo_plot   = pmax(lower, -5 + 0.05),
      hi_plot   = pmin(upper,  5 - 0.05),
      lo_trunc  = lower < -5,
      hi_trunc  = upper >  5,
      md_plot   = pmax(pmin(md, 4.95), -4.95),
      est_label = paste0(
         sprintf("%.2f", md),
         " [", sprintf("%.2f", lower), ", ", sprintf("%.2f", upper), "]",
         ifelse(sig, "*", "")),
      k_label   = as.character(k),
      i2_label  = ifelse(is.na(i2_pct), "n/a", paste0(sprintf("%.1f", i2_pct), "%")),
      color_var = case_when(
         row_type == "overall"                        ~ "Overall",
         subgroup_level == "High vs. low protein"     ~ "High vs. low protein",
         subgroup_level == "Protein-matched"          ~ "Protein-matched",
         TRUE                                         ~ subgroup_level),
      row_label = case_when(
         row_type == "overall" & !outcome %in% outcomes_ordered ~ "",
         row_type == "overall" ~ "Overall",
         TRUE ~ subgroup_level))

arrows_lo <- df %>% filter(lo_trunc)
arrows_hi <- df %>% filter(hi_trunc)
y_max  <- max(c(group_label_y, group_label_y_remaining)) + 1.2
y_lims <- c(0.5, y_max)

all_labels <- setNames(
   c(df %>% arrange(y) %>% pull(row_label)),
   df %>% arrange(y) %>% pull(y))

remaining_y <- df %>%
   filter(row_type == "overall", !outcome %in% outcomes_ordered) %>%
   dplyr::select(y, outcome_label)

all_labels[as.character(remaining_y$y)] <- remaining_y$outcome_label

# ── 1. Forest plot ─────────────────────────────────────────────────────────────
p_forest <- ggplot(df, aes(y = y)) +
   
   # Shading: subgroup outcomes only
   geom_rect(data = data.frame(
         ymin     = group_label_y - 3.2,
         ymax     = group_label_y - 0.1,
         fill_alt = seq_along(group_label_y) %% 2 == 0),
      aes(ymin = ymin, ymax = ymax, fill = fill_alt),
      xmin = -Inf, xmax = Inf, inherit.aes = FALSE, alpha = 0.06) +
   
   # Bold labels for subgroup outcome groups
   annotate("text", x = -4.95, y = group_label_y,
            label = outcome_labels_ordered,
            hjust = 0, vjust = 0.5, size = 3.2, fontface = "bold", color = "gray20") +
   
   geom_vline(xintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.4) +
   
   geom_hline(yintercept = max(group_label_y_remaining) + 0.8,
              color = "gray60", linetype = "dashed", linewidth = 0.4) +
   
   # CI lines 
   geom_segment(aes(x = lo_plot, xend = hi_plot, yend = y,
          color = color_var), linewidth = 0.6) +
   
   geom_segment(data = arrows_lo,
      aes(x = lo_plot + 0.2, xend = lo_plot, yend = y, color = color_var),
      arrow = arrow(length = unit(0.10, "cm"), type = "closed"), linewidth = 0.6) +
   
   geom_segment(data = arrows_hi,
      aes(x = hi_plot - 0.2, xend = hi_plot, yend = y, color = color_var),
      arrow = arrow(length = unit(0.10, "cm"), type = "closed"), linewidth = 0.6) +
   
   # Filled diamonds for non-significant
   geom_point(data = df %>% filter(!sig),
      aes(x = md_plot, fill = color_var),
      shape = 23, size = 2.7, stroke = 0.55, show.legend = FALSE) +
   
   # Filled circles for significant
   geom_point(data = df %>% filter(sig),
              aes(x = md_plot, fill = color_var),
              shape = 21, size = 2.7, color = "black", 
              stroke = 0.55, show.legend = FALSE) +
   
   scale_y_continuous(
      limits = y_lims, breaks = df$y, labels = all_labels, expand = c(0, 0)) +
   
   scale_color_manual(
      values = c(
         "High vs. low protein" = "#0072B5FF",
         "Protein-matched"      = "#BC3C29FF",
         "Overall"              = "#8E44AD"),
      name = "Subgroup") +
   scale_fill_manual(
      values = c(
         "High vs. low protein" = "#0072B5FF",
         "Protein-matched"      = "#BC3C29FF",
         "Overall"              = "#8E44AD",
         "FALSE"                = "white",
         "TRUE"                 = "gray70"),
      guide = "none") +
   #scale_linewidth(range = c(0.8, 1.6), guide = "none") +
   scale_x_continuous(
      limits = c(-5, 3.5), breaks = c(-4, -2, 0, 2), oob = squish, expand = c(0, 0)) +
   
   labs(title = "Forest Plot of Body Composition Outcomes by Treatment Type",
        x = NULL, y = NULL) +
   
   theme_minimal(base_size = 11) +
   theme(
      plot.title         = element_text(face = "bold", size = 12),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_line(color = "gray90"),
      axis.text.y        = element_text(size = 8.5, color = "gray40"),
      axis.text.x        = element_text(size = 8.5, color = "gray40"),
      legend.position    = "bottom",
      legend.title       = element_text(size=9),
      plot.margin        = margin(5, 2, 5, 5)) +
   guides(color = guide_legend(
         override.aes = list(linewidth = 1.2)))  # thicker lines in legend


## 2-4. Annotation panels ####
p_est <- ggplot(df, aes(x = 0, y = y, label = est_label)) +
   coord_cartesian(clip = "off") +  # never crop a long label or its "*"
   geom_text(aes(fontface = ifelse(row_type == "overall", "bold", "plain")),
             hjust = 0, size = 3.1, family = "sans", color = "gray20") +
   annotate("text", x = 0, y = y_max - 0.3, label = "Effect [95% CI]",
            hjust = 0, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = y_lims, expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 0, 5, 2))

p_k <- ggplot(df, aes(x = 0.5, y = y, label = k_label)) +
   geom_text(aes(fontface = ifelse(row_type == "overall", "bold", "plain")),
             hjust = 0.5, size = 3.1, family = "sans", color = "gray25") +
   annotate("text", x = 0.5, y = y_max - 0.3, label = "k",
            hjust = 0.5, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = y_lims, expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 0, 5, 0))

p_i2 <- ggplot(df, aes(x = 0.5, y = y, label = i2_label)) +
   geom_text(aes(fontface = ifelse(row_type == "overall", "bold", "plain")),
             hjust = 0.5, size = 3.1, family = "sans", color = "gray25") +
   annotate("text", x = 0.5, y = y_max - 0.3, label = "I²",
            hjust = 0.5, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = y_lims, expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 5, 5, 4))

# ── 5. Combine ────────────────────────────────────────────────────────────────
combined <- p_forest + p_est + p_k + p_i2 +
   # Estimate column widened from 0.65 to 0.9 (20 Oct 2026), matching the
   # overall summary plot: at 0.65 the trailing "*" (p < 0.05) was cut off.
   plot_layout(widths = c(3.1, 0.9, 0.2, 0.35)) +
   plot_annotation(
      # Caption wording matches the manuscript (16 Nov 2026): the Methods define
      # the figure marker as *p < 0.05; k counts trials; subgroups need 6+ trials.
      caption = paste0("* and filled circles indicate p < 0.05. Overall estimates are in bold. k = number of trials. ",
                 "Subgroups are shown only for outcomes with six or more trials."),
      theme   = theme(plot.caption = element_text(size = 8, color = "gray50", hjust = 0)))

print(combined)

# PNG format
ggsave(file.path("figures", "forest_plot_treatment.png"), plot = combined, width = 9, height = 7, dpi = 300)

# PDF (vector format, no dpi needed)
ggsave(file.path("figures", "forest_plot_treatment.pdf"),
       plot     = combined,
       width    = 9, height   = 7)


# Summary Forest Plot by Exercise ####
df_sub_treatment <- df_sub %>% filter(subgroup_var == "anyexercise")

outcomes_ordered <- rev(c("Body weight", "Body fat mass", "Body lean mass",
                          "Body fat", "Waist circumference"))

outcome_labels <- tibble::tribble(
   ~outcome,                                    ~outcome_label,
   "Body weight",                               "Body weight (kg)",
   "Body fat mass",                             "Body fat mass (kg)",
   "Body lean mass",                            "Body lean mass (kg)",
   "Body fat",                                  "Body fat (%)",
   "Waist circumference",                       "Waist circumference (cm)",
   "BMI",                                       "BMI (kg/m²)",
   "Central adiposity",                         "Central adiposity (SMD)",
   "Hip circumference",                         "Hip circumference (cm)",
   "Waist-hip ratio",                           "Waist-hip ratio",
   "Bone mineral density",                      "Bone mineral density (SMD)",
   "Thigh muscle density",                      "Thigh muscle density (% change)",
   "Thigh muscle cross-sectional area",         "Thigh muscle CSA (% change)")

# Define remaining_outcomes before using it
remaining_outcomes <- rev(c(
   "BMI",
   "Central adiposity",
   "Hip circumference",
   "Waist-hip ratio",
   "Thigh muscle cross-sectional area",
   "Thigh muscle density",
   "Bone mineral density"))

# Compute labels
outcome_labels_ordered   <- outcome_labels$outcome_label[match(outcomes_ordered,   outcome_labels$outcome)]
outcome_labels_remaining <- outcome_labels$outcome_label[match(remaining_outcomes, outcome_labels$outcome)]

all_rows              <- list()
group_label_y         <- numeric(length(outcomes_ordered))
group_label_y_remaining <- numeric(length(remaining_outcomes))
current_y             <- 1

# ── Remaining outcomes first (bottom of plot) ──
for (i in seq_along(remaining_outcomes)) {
   oc <- remaining_outcomes[i]
   ov <- df_overall %>% filter(outcome == oc) %>% mutate(y = current_y)
   group_label_y_remaining[i] <- current_y   # label on same row as point
   current_y <- current_y + 1.3              # just a small gap between rows
   all_rows <- c(all_rows, list(ov))
}

current_y <- current_y + 1  

# ── Subgroup outcomes on top ──
for (i in seq_along(outcomes_ordered)) {
   oc <- outcomes_ordered[i]
   
   hp <- df_sub_treatment %>%
      filter(outcome == oc, subgroup_level == "No") %>%
      mutate(y = current_y); current_y <- current_y + 1
   rm <- df_sub_treatment %>%
      filter(outcome == oc, subgroup_level == "Yes") %>%
      mutate(y = current_y); current_y <- current_y + 1
   ov <- df_overall %>%
      filter(outcome == oc) %>%
      mutate(y = current_y); current_y <- current_y + 1
   
   group_label_y[i] <- current_y
   current_y <- current_y + 1.3
   all_rows <- c(all_rows, list(hp, rm, ov))
}

df <- bind_rows(all_rows) %>%
   dplyr::select(-outcome_label) %>%
   left_join(outcome_labels, by = "outcome") %>%
   mutate(
      ci_half   = (upper - lower) / 2,
      precision = 1 / ci_half,
      i2_pct    = i2*100,
      lo_plot   = pmax(lower, -5 + 0.05),
      hi_plot   = pmin(upper,  5 - 0.05),
      lo_trunc  = lower < -5,
      hi_trunc  = upper >  5,
      md_plot   = pmax(pmin(md, 4.95), -4.95),
      est_label = paste0(
         sprintf("%.2f", md),
         " [", sprintf("%.2f", lower), ", ", sprintf("%.2f", upper), "]",
         ifelse(sig, "*", "")),
      k_label   = as.character(k),
      i2_label  = ifelse(is.na(i2_pct), "n/a", paste0(sprintf("%.1f", i2_pct), "%")),
      color_var = case_when(
         row_type == "overall"      ~ "Overall",
         subgroup_level == "No"     ~ "No exercise",
         subgroup_level == "Yes"    ~ "Exercise",
         TRUE                                         ~ subgroup_level),
      row_label = case_when(
         row_type == "overall" & !outcome %in% outcomes_ordered ~ "",
         row_type == "overall" ~ "Overall",
         subgroup_level == "Yes" ~ "Exercise",
         subgroup_level == "No"  ~ "No exercise",
         TRUE ~ subgroup_level))

arrows_lo <- df %>% filter(lo_trunc)
arrows_hi <- df %>% filter(hi_trunc)
y_max  <- max(c(group_label_y, group_label_y_remaining)) + 1.2
y_lims <- c(0.5, y_max)

all_labels <- setNames(
   c(df %>% arrange(y) %>% pull(row_label)),
   df %>% arrange(y) %>% pull(y))

remaining_y <- df %>%
   filter(row_type == "overall", !outcome %in% outcomes_ordered) %>%
   dplyr::select(y, outcome_label)

all_labels[as.character(remaining_y$y)] <- remaining_y$outcome_label

# ── 1. Forest plot ─────────────────────────────────────────────────────────────
p_forest <- ggplot(df, aes(y = y)) +
   
   # Shading: subgroup outcomes only
   geom_rect(data = data.frame(
      ymin     = group_label_y - 3.2,
      ymax     = group_label_y - 0.1,
      fill_alt = seq_along(group_label_y) %% 2 == 0),
      aes(ymin = ymin, ymax = ymax, fill = fill_alt),
      xmin = -Inf, xmax = Inf, inherit.aes = FALSE, alpha = 0.06) +
   
   # Bold labels for subgroup outcome groups
   annotate("text", x = -4.95, y = group_label_y,
            label = outcome_labels_ordered,
            hjust = 0, vjust = 0.5, size = 3.2, fontface = "bold", color = "gray20") +
   
   geom_vline(xintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.4) +
   
   geom_hline(yintercept = max(group_label_y_remaining) + 0.8,
              color = "gray60", linetype = "dashed", linewidth = 0.4) +
   
   # CI lines 
   geom_segment(aes(x = lo_plot, xend = hi_plot, yend = y,
                    color = color_var), linewidth = 0.6) +
   
   geom_segment(data = arrows_lo,
                aes(x = lo_plot + 0.2, xend = lo_plot, yend = y, color = color_var),
                arrow = arrow(length = unit(0.10, "cm"), type = "closed"), linewidth = 0.6) +
   
   geom_segment(data = arrows_hi,
                aes(x = hi_plot - 0.2, xend = hi_plot, yend = y, color = color_var),
                arrow = arrow(length = unit(0.10, "cm"), type = "closed"), linewidth = 0.6) +
   
   # Filled diamonds for non-significant
   geom_point(data = df %>% filter(!sig),
              aes(x = md_plot, fill = color_var),
              shape = 23, size = 2.7, stroke = 0.55, show.legend = FALSE) +
   
   # Filled circles for significant
   geom_point(data = df %>% filter(sig),
              aes(x = md_plot, fill = color_var),
              shape = 21, size = 2.7, color = "black", 
              stroke = 0.55, show.legend = FALSE) +
   
   scale_y_continuous(
      limits = y_lims, breaks = df$y, labels = all_labels, expand = c(0, 0)) +
   scale_color_manual(
      values = c(
         "No exercise" = "#0072B5FF",
         "Exercise"    = "#BC3C29FF",
         "Overall"     = "#8E44AD"),   
      name = "Subgroup") +
   
   scale_fill_manual(
      values = c(
         "No exercise" = "#0072B5FF",
         "Exercise"    = "#BC3C29FF",
         "Overall"     = "#8E44AD",
         "FALSE"       = "white",
         "TRUE"        = "gray70"),
      guide = "none") +
   
   #scale_linewidth(range = c(0.8, 1.6), guide = "none") +
   scale_x_continuous(
      limits = c(-5, 3.5), breaks = c(-4, -2, 0, 2), oob = squish, expand = c(0, 0)) +
   
   labs(title = "Forest Plot of Body Composition Outcomes by Exercise Status",
        x = NULL, y = NULL) +
   
   theme_minimal(base_size = 11) +
   theme(
      plot.title         = element_text(face = "bold", size = 12),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_line(color = "gray90"),
      axis.text.y        = element_text(size = 8.5, color = "gray40"),
      axis.text.x        = element_text(size = 8.5, color = "gray40"),
      legend.position    = "bottom",
      legend.title       = element_text(size=9),
      plot.margin        = margin(5, 2, 5, 5)) +
   guides(color = guide_legend(
      override.aes = list(linewidth = 1.2)))  # thicker lines in legend


## 2-4. Annotation panels ####
p_est <- ggplot(df, aes(x = 0, y = y, label = est_label)) +
   coord_cartesian(clip = "off") +  # never crop a long label or its "*"
   geom_text(aes(fontface = ifelse(row_type == "overall", "bold", "plain")),
             hjust = 0, size = 3.1, family = "sans", color = "gray20") +
   annotate("text", x = 0, y = y_max - 0.3, label = "Effect [95% CI]",
            hjust = 0, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = y_lims, expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 0, 5, 2))

p_k <- ggplot(df, aes(x = 0.5, y = y, label = k_label)) +
   geom_text(aes(fontface = ifelse(row_type == "overall", "bold", "plain")),
             hjust = 0.5, size = 3.1, family = "sans", color = "gray25") +
   annotate("text", x = 0.5, y = y_max - 0.3, label = "k",
            hjust = 0.5, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = y_lims, expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 0, 5, 0))

p_i2 <- ggplot(df, aes(x = 0.5, y = y, label = i2_label)) +
   geom_text(aes(fontface = ifelse(row_type == "overall", "bold", "plain")),
             hjust = 0.5, size = 3.1, family = "sans", color = "gray25") +
   annotate("text", x = 0.5, y = y_max - 0.3, label = "I²",
            hjust = 0.5, size = 3.3, fontface = "bold") +
   scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
   scale_y_continuous(limits = y_lims, expand = c(0, 0)) +
   theme_void() +
   theme(plot.margin = margin(5, 5, 5, 4))

# ── 5. Combine ────────────────────────────────────────────────────────────────
combined2 <- p_forest + p_est + p_k + p_i2 +
   # Estimate column widened from 0.65 to 0.9 (20 Oct 2026), matching the
   # overall summary plot: at 0.65 the trailing "*" (p < 0.05) was cut off.
   plot_layout(widths = c(3.1, 0.9, 0.2, 0.35)) +
   plot_annotation(
      # Caption wording matches the manuscript (16 Nov 2026): the Methods define
      # the figure marker as *p < 0.05; k counts trials; subgroups need 6+ trials.
      caption = paste0("* and filled circles indicate p < 0.05. Overall estimates are in bold. k = number of trials. ",
                 "Subgroups are shown only for outcomes with six or more trials."),
      theme   = theme(plot.caption = element_text(size = 8, color = "gray50", hjust = 0)))

print(combined2)


ggsave(file.path("figures", "forest_plot_exercise.png"), plot = combined2, width = 9, height = 7, dpi = 300)




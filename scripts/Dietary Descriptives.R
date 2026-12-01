#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# DIETARY INTAKE DESCRIPTIVES AND FIGURES
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Last updated: 20 Oct 2026
#
# RUN ORDER: standalone (does not need the analysis scripts).
#
# PURPOSE: summarizes energy and macronutrient intake by treatment type and
# draws the dietary figures.
#   - Combined_TEI_Macros (manuscript Figure 4): energy intake, %E by arm,
#     and treatment-minus-comparator differences
#   - Sankey Dietary Fractions (manuscript Figure 3): manipulated treatment
#     and comparator foods, split by protein matching
#   - Supporting plots: Macro Plotgrid Protein-Matched, TEI_by_Protein Matched
#
# INPUT:  ../Meat BW database.xlsx (master, read-only), sheet 'Review Data'
#         Public release falls back to data/Meat_Extraction_Database.xlsx.
# OUTPUT: figures/ (PNG and PDF)
#
# NOTE: Figure 3's comparator category 'Soy / legumes / mushrooms' also holds
# Mitchell 2021's fish comparator (see categorize_comparator).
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

# Note: Hmisc (loaded below, after dplyr) masks summarize(); every summarize()
# call in this script is written as dplyr::summarize() for that reason.
Install_And_Load(c("RColorBrewer", "tidyverse", "ggplot2","readxl", "ggfittext", "forcats",
                   "ggpubr", "ggrepel", "ggtext","ggthemes",  "grid", "gridExtra", "gtable", 
                   "vcd","cowplot","ggExtra","viridis","stringr","meta","metafor", "pwr","writexl", "readxl", 
                   "dplyr", "furniture", "data.table", "psych", "skimr", "gtsummary", "kableExtra", 
                   "magick","multcomp",  "webshot2", "gmodels", "corrplot", "Hmisc", "purrr", "knitr", 
                   "flextable", "scales", "magick" , "dmetar", "readr", "tidyr", "patchwork", "ggalluvial",
                   "colorspace", "treemapify", "scales", "paletteer", "janitor", "ggpattern"))

## Read in the data ####
#data_diet <- read_excel("input/Dietary Intake copy.xlsx", sheet ="Protein Intake" , col_names = TRUE)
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
data_MA <- read_excel(db_path, sheet ="Review Data" , col_names = TRUE)

output_dir <- "figures"   # or full path

if (!dir.exists(output_dir)) {
   dir.create(output_dir, recursive = TRUE)
}

# Optional: drop the "Overall Mean" pseudo-row from plotting
# data_diet <- data_diet %>%
#    dplyr::filter(Citation != "Overall Mean") %>%
#    mutate(Lean = factor(Lean, levels = c("Lean", "Not lean/NS")))

# Replace all spaces in column names with periods 
data_MA  <- data_MA    %>% clean_names()
#data_diet      <- data_diet        %>% clean_names()

names(data_MA)
#names(data_diet)

# Describe dataset
dplyr::glimpse(data_MA)

## Clean column names (keeps your originals readable but easier to work with) ####
data_MA2 <- data_MA %>%
   rename(trt_pcte_protein  = trt_protein_intake_percent_e,
          comp_pcte_protein = comp_protein_intake_percent_e,
          trt_pcte_carb     = trt_carb_intake_percent_e,
          comp_pcte_carb    = comp_carb_intake_percent_e,
          trt_pcte_fat      = trt_fat_intake_percent_e,
          comp_pcte_fat     = comp_fat_intake_percent_e,
          trt_kcal          = trt_tei_kcal_d,
          comp_kcal         = comp_tei_kcal_d,
          trt_g_kg_d_protein = trt_protein_intake_g_kg_d,
          trt_g_protein     = trt_protein_intake_g_d,
          trt_g_carb        = trt_carb_intake_g_d,
          trt_g_fat         = trt_fat_intake_g_d,
          comp_g_kg_d_protein = comp_protein_intake_g_kg_d,
          comp_g_protein    = comp_protein_intake_g_d,
          comp_g_carb       = comp_carb_intake_g_d,
          comp_g_fat        = comp_fat_intake_g_d,
          trt_g_fiber       = trt_fiber_intake_g_d,
          comp_g_fiber      = comp_fiber_intake_g_d,
          trt_pcte_sum      = trt_sum_percent_e,
          comp_pcte_sum     = comp_sum_percent_e,
          bckgrd_redmeat    = background_diet_included_red_meat,
          lov               = lacto_ovo_vegetarian_comparator,
          trt_manipulated   = trt_manipulated_dietary_fraction,
          comp_manipulated  = comp_manipulated_dietary_fraction,
          trt_protein_srce  = trt_primary_protein_source,
          comp_protein_srce = comp_primary_protein_source)

## Count each trial once in Figure 4 (30 Nov 2026) ####
# Campbell 2010 and Wells 2003 are companion reports of the Leidy 2007 and
# Haub 2002 trials. Before 30 Nov 2026 Figure 4 counted publications, so these
# two trials entered the intake means twice. They are dropped here so Figure 4
# counts trials (k = 5 high-protein, 7 protein-matched). Decided by Jenn.
# Figure 3 (Sankey, section further down) reads the database separately and
# still counts publications; this filter does not touch it.
companion_reports <- c("Campbell 2010", "Wells 2003")
data_MA2 <- data_MA2 %>%
   dplyr::filter(!citation %in% companion_reports)

# Calculate diff variables
data_MA2 <- data_MA2 %>%
   mutate(diff_pcte_protein = trt_pcte_protein - comp_pcte_protein,
          diff_pcte_carb    = trt_pcte_carb    - comp_pcte_carb,
          diff_pcte_fat     = trt_pcte_fat     - comp_pcte_fat,
          diff_tei          = trt_kcal         - comp_kcal)

# Re-code variables and data preparation ####

## make variables numeric 
varsnum <- c("max_intervention_length_days", "sample_size_randomized", "trt_g_kg_d_protein",
             "comp_g_kg_d_protein", "trt_pcte_protein", "comp_pcte_protein", "trt_pcte_carb", 
             "comp_pcte_carb", "trt_pcte_fat", "comp_pcte_fat", "trt_kcal", "comp_kcal", 
             "trt_g_protein", "trt_g_carb", "trt_g_fat", "comp_g_protein", "comp_g_carb", 
             "comp_g_fat",  "trt_g_fiber", "comp_g_fiber", "trt_pcte_sum", "comp_pcte_sum",
             "diff_pcte_protein", "diff_pcte_carb", "diff_pcte_fat", "diff_tei")

data_MA2[,varsnum] <- lapply(data_MA2[,varsnum], as.numeric)


names(data_MA2)


## Reshape to Long Format for %E ####
mac_pctE_long <- data_MA2 %>%
   # Pivot the six pcte columns (trt/comp x protein/carb/fat) into long format
   # names_pattern captures three pieces: group prefix, "pcte", and macro name
   tidyr::pivot_longer(
      cols         = dplyr::matches("^(trt|comp)_pcte_(protein|carb|fat)$"),
      names_to     = c("Group", ".value", "Macro"),
      names_pattern = "^(trt|comp)_(pcte)_(protein|carb|fat)$") %>%
   
   # Recode group and macro labels to clean display names
   dplyr::mutate(
      Group = dplyr::recode(Group, trt = "Treatment", comp = "Comparator"),
      Macro = dplyr::recode(Macro,
                            protein = "Protein",
                            carb    = "Carbohydrate",
                            fat     = "Fat"),
      # Set factor order for stacked bar display (bottom to top)
      Macro = factor(Macro, levels = c("Fat", "Carbohydrate", "Protein"))) %>%
   
   # Drop rows with missing pcte values or studies excluded from the viz
   dplyr::filter(
      !is.na(pcte),
      include_in_viz == "Y")


## Reshape to long format for diff ####
diff_long <- data_MA2 %>%
   tidyr::pivot_longer(cols = dplyr::matches("^diff_pcte_(protein|carb|fat)$"),
                       names_to = "Macro",
                       values_to = "diff_pcte") %>%
   dplyr::mutate(Macro = dplyr::recode(Macro,
                                       diff_pcte_protein = "Protein",
                                       diff_pcte_carb    = "Carbohydrate",
                                       diff_pcte_fat     = "Fat"),
                 Macro = factor(Macro, levels = c("Protein", "Carbohydrate", "Fat"))) %>%
   dplyr::filter(!is.na(diff_pcte),
                 include_in_viz == "Y")


## Reshape to long format for g/d ####
mac_g_long <- data_MA2 %>%
   tidyr::pivot_longer(cols = dplyr::matches("^(trt|comp)_g_(protein|carb|fat|fiber)$"),
      names_to = c("Group", ".value", "Macro"),
      names_pattern = "^(trt|comp)_(g)_(protein|carb|fat)$") %>%
   dplyr::mutate(
      Group = dplyr::recode(Group, trt = "Treatment", comp = "Comparator"),
      Macro = dplyr::recode(Macro,
                            protein = "Protein",
                            carb    = "Carbohydrate",
                            fat     = "Fat",
                            fiber   = "Fiber"),
      Macro = factor(Macro, levels = c("Fat", "Carbohydrate", "Protein"))) %>%
   dplyr::filter(!is.na(g),
                 include_in_viz == "Y")


# Optional data check: flag rows where macros don't sum ~100 within each Study x Group
data_sum <- mac_pctE_long %>%
   group_by(citation, lean, protein_matched, Group) %>%
   dplyr::summarize(sum_pcte = sum(pcte), .groups = "drop")


# Create facet labels with k
facet_labels <- diff_long %>%
   filter(!is.na(diff_pcte)) %>%          # only rows contributing data
   group_by(protein_matched) %>%
   dplyr::summarize(k_total = n_distinct(citation),
      .groups = "drop") %>%
   mutate(facet_lab = paste0(protein_matched, "\n(k = ", k_total, ")"))

labeller_vec <- setNames(facet_labels$facet_lab,
                         facet_labels$protein_matched)



# Plot: Stacked %E bars by Group within each Citation, faceted by Treatment type ####
p_as_reported <- ggplot(mac_pctE_long, aes(x = citation, y = pcte, fill = Macro)) +
   geom_col(width = 0.85, color = "gray30", linewidth = 0.2) +
   geom_hline(yintercept = 100, linetype = "dashed") +
   facet_grid(rows = vars(protein_matched), cols = vars(Group), scales = "free_x", space = "free_x") +
   scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0.02))) +
   labs(x = NULL, y = "Macronutrient intake (% energy, as reported)", fill = NULL) +
   theme_bw(base_size = 11) +
   theme(
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "top")

p_as_reported

# Macros Summarized by Group and Treatment ####

# 1) Summarize across studies by Treatment type × Group × Macro
mac_summary <- mac_pctE_long %>%
   group_by(protein_matched, Group, Macro) %>%
   dplyr::summarize(
      k = dplyr::n_distinct(citation),   # safer than n()
      mean_pcte = mean(pcte, na.rm = TRUE),
      sd_pcte   = sd(pcte, na.rm = TRUE),
      se_pcte   = sd_pcte / sqrt(k),
      .groups = "drop") %>%
   mutate(Group = factor(Group, levels = c("Comparator", "Treatment")),
          ci_lower = mean_pcte - 1.96 * se_pcte,
          ci_upper = mean_pcte + 1.96 * se_pcte)

# 2) Assign colors
paletteer_d("suffrager::CarolMan")

macro_cols_light <- c("Protein"      = "#E8A9AA",
                      "Carbohydrate" = "#A0BDD9",   
                      "Fat"          = "#B3CEAB")   

macro_cols <- c("Protein"      = "#C0484A",
                "Carbohydrate" = "#3E78B2",   
                "Fat"          = "#6A9D6A")   

# 3) Compute stacked positions for 95% CIs
mac_summary_ci <- mac_summary %>%
   dplyr::arrange(protein_matched, Group, Macro) %>%  # Macro order matters
   dplyr::group_by(protein_matched, Group) %>%
   dplyr::mutate(
      y_min = dplyr::lag(cumsum(mean_pcte), default = 0),
      y_max = cumsum(mean_pcte),
      y_mid = (y_min + y_max) / 2,
      
      # CI around the segment mean, centered at the segment midpoint
      ci_ymin = y_mid - 1.96 * se_pcte,
      ci_ymax = y_mid + 1.96 * se_pcte) %>%
   dplyr::ungroup()


# 4) Create plot
p_grouped <- ggplot(mac_summary,
                    aes(x = Group, y = mean_pcte, fill = Macro, alpha = Group)) +
   geom_col(width = 0.78, color = "gray30", linewidth = 0.2) +
   scale_alpha_manual(values = c("Comparator" = 0.45, "Treatment" = 1), guide = "none") +
   geom_text(
      aes(label = ifelse(mean_pcte >= 5, sprintf("%.1f", mean_pcte), "")),
      position = position_stack(vjust = 0.5),
      size = 3.5, color = "black", fontface = "bold") +
   geom_hline(yintercept = 100, linetype = "dashed", linewidth = 0.3) +
   scale_fill_manual(values = macro_cols, drop = FALSE) +
   scale_y_continuous(limits = c(0, 102),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.01))) +
   labs(x = NULL,
        y = "Mean macronutrient intake\n(%E)",
        fill = NULL, alpha = NULL) +
   facet_grid(. ~ protein_matched,
      labeller = labeller(protein_matched = labeller_vec)) +
   theme_bw(base_size = 11) +
   theme(panel.grid.major.x = element_blank(),
         panel.grid.minor = element_blank(),
         panel.grid.major.y = element_line(linewidth = 0.25, color = "gray90"),
         
         strip.background = element_rect(fill = "gray92", color = "gray60", linewidth = 0.3),
         strip.text = element_text(face = "bold", size=11),
         
         axis.text.x = element_text(face = "plain", size=11),
         axis.text.y = element_text(size=11),
         axis.title.y = element_text(size=12, margin = margin(r = 8)),
         legend.position = "top",
         legend.direction = "horizontal",
         legend.justification = "center",
         legend.box = "horizontal",
         plot.margin = margin(6, 10, 6, 6),
         panel.spacing.x = unit(0.8, "lines"))

p_grouped


# Plot the difference between Trt and Comp ####
diff_summary <- diff_long %>%
   group_by(protein_matched, Macro) %>%
   dplyr::summarize(
      k = sum(!is.na(diff_pcte)),
      mean_diff = mean(diff_pcte, na.rm = TRUE),
      sd_diff   = sd(diff_pcte, na.rm = TRUE),
      se_diff   = sd_diff / sqrt(k),
      .groups = "drop")

p_diff <- ggplot(diff_summary, aes(x = Macro, y = mean_diff, fill = Macro)) +
   geom_hline(yintercept = 0, linewidth = 0.4) +
   geom_col(width = 0.7, color = "gray30", linewidth = 0.2, alpha = 0.9) +
   geom_errorbar(aes(ymin = mean_diff - sd_diff, ymax = mean_diff + sd_diff),
                 width = 0.15, linewidth = 0.4) +
   
   geom_point(data = dplyr::filter(diff_long, !is.na(diff_pcte)),
      aes(x = Macro, y = diff_pcte, fill = Macro),
      position = position_jitter(width = 0.12, height = 0),
      shape = 21, size = 2.2, stroke = 0.4,
      alpha = 0.45, color = "black",
      inherit.aes = FALSE) +
   
   geom_text(aes(label = sprintf("%.1f", mean_diff)),
             position = position_nudge(x = 0.2),
             vjust = ifelse(diff_summary$mean_diff >= 0, -0.6, 1.2),
             size = 3.5, fontface = "bold") +
   scale_fill_manual(values = macro_cols, guide = "none") +
   facet_grid(
      . ~ protein_matched,
      labeller = labeller(protein_matched = labeller_vec)) +
   labs(x = NULL,
      y = "Mean difference \n (Trt − Comp), %E",
      fill = NULL) +
   theme_bw(base_size = 11) +
   theme(panel.grid.major.x = element_blank(),
         panel.grid.minor = element_blank(),
         panel.grid.major.y = element_line(linewidth = 0.25, color = "gray90"),
         
         strip.background = element_rect(fill = "gray92", color = "gray60", linewidth = 0.3),
         strip.text = element_text(face = "bold", size=11),
         
         axis.text.x = element_text(face = "plain", size=11),
         axis.text.y = element_text(size=11),
         axis.title.y = element_text(size=12, margin = margin(r = 8)),
         
         plot.margin = margin(6, 10, 6, 6),
         panel.spacing.x = unit(0.8, "lines"),
         legend.position = "bottom")

p_diff


### Patch the two plots together ####
macro_plotgrid <- p_grouped / p_diff + 
   plot_layout(heights = c(1.5, 1)) +
   plot_annotation(tag_levels = "A") &
   theme(plot.tag = element_text(size = 18, face = "bold"),
      plot.tag.position = c(0.02, 0.96))

macro_plotgrid

ggsave(filename = file.path(output_dir, "Macro Plotgrid Protein-Matched.png"),
       plot     = macro_plotgrid,
       width    = 9, height   = 9, dpi      = 600)

ggsave(filename = file.path(output_dir, "Macro Plotgrid Protein-Matched.pdf"),
       plot     = macro_plotgrid,
       width    = 10, height   = 10, device   = cairo_pdf)


# TEI Viz ####
tei_long <- data_MA2 %>%
   dplyr::select(citation, protein_matched, lean, trt_kcal, comp_kcal) %>%
   pivot_longer(
      cols = c(comp_kcal, trt_kcal),
      names_to = "Group",
      values_to = "tei_kcal") %>%
   mutate(Group = recode(Group,
                         comp_kcal = "Comparator",
                         trt_kcal  = "Treatment"),
          Group = factor(Group, levels = c("Comparator", "Treatment")),
          Treatment = as.character(protein_matched)) %>%
   filter(!is.na(tei_kcal))

tei_summary <- tei_long %>%
   group_by(protein_matched, Group) %>%
   dplyr::summarize(k = n(),
             mean_tei = mean(tei_kcal, na.rm = TRUE),
             sd_tei   = sd(tei_kcal, na.rm = TRUE),
             se_tei   = sd_tei / sqrt(k),
             .groups = "drop")

# Helper for mean ± SD
mean_sd_df <- function(x) {
   m <- mean(x, na.rm = TRUE)
   s <- sd(x, na.rm = TRUE)
   data.frame(y = m, ymin = m - s, ymax = m + s)
}

# Summary for mean labels (more control than stat_summary text)
tei_mean_lbl <- tei_long %>%
   group_by(Treatment, Group) %>%
   dplyr::summarize(mean_tei = mean(tei_kcal, na.rm = TRUE), .groups = "drop") %>%
   mutate(label = sprintf("%.0f", mean_tei))

# Compute Means
tei_means <- tei_long %>%
   group_by(protein_matched, Group) %>%
   mutate(protein_matched = as.character(protein_matched)) %>%
   dplyr::summarize(mean_tei = mean(tei_kcal, na.rm = TRUE), .groups = "drop")

# Compute difference in TEI between groups
tei_panel_diff <- tei_means %>%
   group_by(protein_matched) %>%
   dplyr::summarize(diff = mean_tei[Group == "Treatment"] -
         mean_tei[Group == "Comparator"],
      .groups = "drop") %>%
   mutate(label = sprintf("Δ = %+.0f kcal/day", diff),
          protein_matched = as.character(protein_matched)) 

# Assign color palette
group_cols_light <- c("Comparator" = "#8DC4C4", "Treatment"  = "#B8ADCC")
group_cols_mid <- c("Comparator" = "gray60", "Treatment" = "gray30")
group_cols_dark <- c("Comparator" = "#246060", "Treatment"  = "#554878")

p_tei_pretty <- ggplot(tei_long, aes(x = Group, y = tei_kcal)) +
   theme_bw(base_size = 11) +
   geom_boxplot(
      aes(fill = Group),
      width = 0.55, outlier.shape = NA,
      linewidth = 0.35, color = "black",
      alpha = 0.85) +
   
   # Mean ± SD whiskers (behind mean)
   stat_summary(fun.data = mean_sd_df,
      geom = "errorbar",
      width = 0.18,
      linewidth = 0.5,
      color = "gray20") +
   
   # Connect paired Comparator/Treatment points for each study with thin lines.
   # Note: geom_line() requires a non-jittered x position to connect correctly,
   # so it uses the raw Group factor levels, not the jittered positions.
   # geom_line(aes(group = citation),
   #    color     = "gray40",
   #    linewidth = 0.3,
   #    alpha     = 0.6) +
   
   # Raw study points (jittered) 
   geom_jitter(
      width = 0.03, size = 3, alpha=0.9,
      shape = 21, fill = "white", color="gray20") +
   
   # Mean diamonds 
   geom_point(data = tei_means,
      aes(x = Group, y = mean_tei, fill = Group),
      shape = 23, size = 4, stroke = 0.6,
      color = "black") +
   
   # Mean label (slight right offset + white halo effect)
   geom_text(data = tei_means,
      aes(x = Group, y = mean_tei, label = sprintf("%.0f", mean_tei)),
      nudge_x = 0.15,
      nudge_y = 20,
      size = 3.5,
      fontface = "bold",
      color = "black",
      inherit.aes = FALSE) +
   geom_text(data = tei_panel_diff,
      aes(x = 1.5, y = -Inf, label = label),
      hjust = 0.5, vjust = -0.8,
      inherit.aes = FALSE,
      size = 4,
      fontface = "bold") +
   scale_y_continuous(expand = expansion(mult = c(0.10, 0.05))) +
   scale_fill_manual(values=group_cols_mid, guide = "none") +
   scale_color_manual(values=group_cols_mid, guide= "none") +
   facet_grid(. ~ protein_matched,
      labeller = labeller(protein_matched = labeller_vec)) +
   labs(x = NULL, y = "Total energy intake\n(kcal/day)") +
   theme(panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.25, color = "gray90"),
      
      strip.background = element_rect(fill = "gray92", color = "gray60", linewidth = 0.3),
      strip.text = element_text(face = "bold", size=11),
      
      axis.text.x = element_text(face = "plain", size=11),
      axis.text.y = element_text(size=11),
      axis.title.y = element_text(size=12, margin = margin(r = 8)),
      
      plot.margin = margin(6, 10, 6, 6),
      panel.spacing.x = unit(0.8, "lines"))

p_tei_pretty

# Caption Text: Points represent study-level mean TEI for each arm; boxplots summarize the distribution across studies; diamonds indicate the mean; whiskers show mean ± SD (between-study heterogeneity).

ggsave(filename = file.path(output_dir, "TEI_by_Protein Matched.png"),
   plot     = p_tei_pretty,
   width    = 8, height   = 4, dpi      = 600)

ggsave(filename = file.path(output_dir, "TEI_by_Protein Matched.pdf"),
   plot     = p_tei_pretty,
   width    = 8, height   = 4, device   = cairo_pdf)



# Create a 3-panel plot with TEI, Macro Summary, and Macro Diff

# Stitch the three panels vertically: TEI / stacked bars / difference bars.
# Heights are set proportionally; TEI and stacked bars are taller than the diff plot.

# First remove the tei plot legend
p_tei_pretty <- p_tei_pretty + theme(legend.position = "none")

# Then stitch together the plot
combined_plot <- p_tei_pretty / p_grouped / p_diff / guide_area() +
   plot_layout(
      heights = c(1, 1.5, 1, 0.15),   # small height for the legend area
      guides  = "collect"              # pulls all legends into the guide_area()
   ) +
   plot_annotation(tag_levels = "A") &
   theme(legend.position  = "bottom",
      plot.tag         = element_text(size = 18, face = "bold"),
      plot.tag.position = c(0.02, 0.96))
combined_plot

# Save as PNG
ggsave(filename = file.path(output_dir, "Combined_TEI_Macros.png"),
   plot     = combined_plot,
   width    = 8,
   height   = 12,   # taller than before to accommodate 3 panels
   dpi      = 600)

# Save as PDF
ggsave(filename = file.path(output_dir, "Combined_TEI_Macros.pdf"),
   plot     = combined_plot,
   width    = 8,
   height   = 12,
   device   = cairo_pdf)


# What about using ggpattern to try cross-hatching?
# Note: ggpattern replaces geom_boxplot with geom_boxplot_pattern.
# Pattern fill distinguishes Comparator vs Treatment; both share one muted base color.

# Single muted slate-teal used for both box fills
box_base_color <- "#7BAAB0"

p_tei_pretty <- ggplot(tei_long, aes(x = Group, y = tei_kcal)) +
   theme_bw(base_size = 11) +
   
   # Patterned boxplots: Comparator gets no hatching, Treatment gets crosshatch
   geom_boxplot_pattern(
      aes(pattern = Group),
      fill            = box_base_color,   # same base color for both groups
      color           = "gray25",
      linewidth       = 0.35,
      outlier.shape   = NA,
      width           = 0.55,
      alpha           = 0.85,
      pattern_color   = "white",         # hatch line color
      #pattern_fill    = "gray25",
      pattern_angle   = 45,
      pattern_density = 0.025,             # controls how dense the hatching is
      pattern_spacing = 0.05,             # controls spacing between hatch lines
      pattern_key_glyph = "rect"          # cleaner legend glyph
   ) +
   
   # Map pattern type: Comparator = no pattern, Treatment = crosshatch
   scale_pattern_manual(
      values = c("Comparator" = "none", "Treatment" = "crosshatch"),
      labels = c("Comparator", "Treatment")) +
   
   # Mean ± SD whiskers
   stat_summary(fun.data  = mean_sd_df,
      geom      = "errorbar",
      width     = 0.18,
      linewidth = 0.5,
      color     = "gray20") +
   
   # Raw study points (jittered); keep white fill so they pop against the hatching
   geom_jitter(width = 0.13, size = 3, alpha = 0.9,
      shape = 21, fill = "white", color = "gray20") +
   
   # Mean diamonds: use group_cols_mid so they retain color distinction
   geom_point(data = tei_means,
      aes(x = Group, y = mean_tei),
      shape = 23, size = 4, stroke = 0.6,
      color = "black", fill = "white") +
   
   # Mean labels
   geom_text(data = tei_means,
      aes(x = Group, y = mean_tei, label = sprintf("%.0f", mean_tei)),
      nudge_x = 0.15,
      nudge_y = 20,
      size     = 3.5,
      fontface = "bold",
      color    = "black",
      inherit.aes = FALSE) +
   
   # Delta labels at bottom of each facet
   geom_text(
      data = tei_panel_diff,
      aes(x = 1.5, y = -Inf, label = label),
      hjust = 0.5, vjust = -0.8,
      inherit.aes = FALSE,
      size     = 4,
      fontface = "bold") +
   
   scale_y_continuous(expand = expansion(mult = c(0.10, 0.05))) +
   scale_color_manual(values = group_cols_mid, guide = "none") +
   
   facet_grid(. ~ protein_matched,
              labeller = labeller(protein_matched = labeller_vec)) +
   
   labs(x = NULL,
        y       = "Total energy intake\n(kcal/day)",
        pattern = "Group") +   # legend title
   
   theme(panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.25, color = "gray90"),
      strip.background   = element_rect(fill = "gray92", color = "gray60", linewidth = 0.3),
      strip.text         = element_text(face = "bold", size = 11),
      axis.text.x        = element_text(face = "plain", size = 11),
      axis.text.y        = element_text(size = 11),
      axis.title.y       = element_text(size = 12, margin = margin(r = 8)),
      plot.margin        = margin(6, 10, 6, 6),
      panel.spacing.x    = unit(0.8, "lines"),
      legend.position    = "right")

p_tei_pretty


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# Sankey Diagram: Manipulated Dietary Fractions (Treatment -> Comparator) ####
# Split by protein-matching status
#
# Input:  ../Meat BW database.xlsx  (sheet: "Review Data")
# Output: sankey_dietary_fractions.png  &  sankey_dietary_fractions.pdf
#
# Inclusion rules:
#   * Only rows where In MA? == "Y"
#   * Each study counted once: for Magkos, Poddar, and Benassi-Evans
#     (which have 2 rows for 2 phases) keep the FIRST row only.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 1. Filter and deduplicate ####
# (a) Keep only studies flagged as included in the meta-analysis (In MA? == Y).
# (b) Each study should appear only once: collapse multi-row studies by
#     keeping the first row per (Authors, Year). This handles Magkos, Poddar,
#     and Benassi-Evans which each have two rows (two study phases).

raw <- read_excel(db_path, sheet ="Review Data" , col_names = TRUE)

dat <- raw %>%
   dplyr::filter(toupper(trimws(`In MA?`)) == "Y") %>%
   distinct(Authors, Year, .keep_all = TRUE)

cat("Studies included after dedup:", nrow(dat), "\n")
cat("Breakdown by protein-matching:\n"); print(dat %>% count(`Protein-Matched`))


## 2. Categorize treatment and comparator dietary fractions ####
# Map raw "Trt Manipulated Dietary Fraction" strings to display categories.
# Logic (first match wins, top-down):
#   * Exact "red meat"                          -> "Red meat"
#   * Contains poultry / assorted / processed   -> "Meat"   (broadest)
#   * Contains lamb or veal                     -> "Red meat" (mixed red meats)
#   * Contains beef or pork                     -> "Beef or pork"
categorize_treatment <- function(x) {
   x <- tolower(x)
   case_when(
      # Catches "red meat", "lean red meat", "fresh red meat", etc. -- any
      # phrase containing "red meat" goes into the Red meat bucket.
      str_detect(x, "red meat")                                   ~ "Red meat",
      str_detect(x, "poultry") |
         str_detect(x, "assorted") |
         str_detect(x, "processed meats")                         ~ "Meat",
      str_detect(x, "lamb") | str_detect(x, "veal")              ~ "Red meat",
      str_detect(x, "beef") | str_detect(x, "pork")              ~ "Beef or pork",
      TRUE                                                       ~ "Other")
}

# Map raw "Comp Manipulated Dietary Fraction" strings to display categories.
# `panel` is needed so that "comparator = lower dose of the same meat"
# (only relevant in high-vs-low-protein studies) gets its own bucket.
categorize_comparator <- function(comp, panel) {
   comp <- tolower(comp)
   case_when(
      str_detect(comp, "milk")                                     ~ "Milk",
      str_detect(comp, "soy") | str_detect(comp, "legume") |
         str_detect(comp, "mushroom") | str_detect(comp, "fish")   ~ "Soy / legumes /\n      mushrooms",
      str_detect(comp, "pasta") | str_detect(comp, "rice") |
         str_detect(comp, "bread") | str_detect(comp, "potato") |
         str_detect(comp, "grain")                                 ~ "Carb-rich\n      (grains/potato)",
      str_detect(comp, "usual")                                    ~ "Usual diet",
      panel == "High vs. low protein" &
         (str_detect(comp, "beef") | str_detect(comp, "pork") |
             str_detect(comp, "lamb") | str_detect(comp, "meat"))  ~ "Less meat, beef,\n      or pork",
      TRUE                                                         ~ "Other")
}

# Apply categorization.
dat <- dat %>%
   mutate(
      Panel   = `Protein-Matched`,
      TrtCat  = categorize_treatment(`Trt Manipulated Dietary Fraction`),
      CompCat = categorize_comparator(`Comp Manipulated Dietary Fraction`, Panel))

# Print audit so the user can verify each mapping.
cat("\nCategory audit (one row per included study):\n")
print(dat %>%
         dplyr::select(Authors, Year, Panel,
                TrtRaw  = `Trt Manipulated Dietary Fraction`,
                CompRaw = `Comp Manipulated Dietary Fraction`,
                TrtCat, CompCat),
      n = Inf)

## 3. Build alluvium data (WIDE format) ####
# One row per study, with Treatment and Comparator category columns.
# Using wide format (rather than pivoting long) lets ggalluvial aggregate
# visually identical flows automatically -- e.g., 4 studies all going
# Beef-or-pork -> Soy/legumes get drawn as ONE band of width 4, not as 4
# stacked unit-ribbons. This matches the style of the original plot.
alluv <- dat %>%
   mutate(Freq = 1) %>%
   dplyr::select(Panel, Treatment = TrtCat, Comparator = CompCat, Freq)


## 4. Style settings ####
# Fixed top-to-bottom ordering of strata so the two panels line up consistently.
trt_levels  <- c("Beef or pork", "Red meat", "Meat")
comp_levels <- c("Soy / legumes /\n      mushrooms",
                 "Carb-rich\n      (grains/potato)",
                 "Usual diet",
                 "Less meat, beef,\n      or pork",
                 "Milk")

# Option C palette: warm rust red treatment bars, deep navy comparator bars,
# sage green ribbons for protein-matched, periwinkle blue ribbons for
# high-vs-low protein. Panel titles are black for visibility.
# TREATMENT_COL  <- "#C44536"   # warm rust red
# COMPARATOR_COL <- "#1F3A5F"   # deep navy
# PANEL_RIBBON   <- c("Protein-matched"      = "#8FB996",   # sage green
#                     "High vs. low protein" = "#6E8FB8")   # periwinkle blue

# Replace the existing color block with:
TREATMENT_COL  <- "#3A3A3A"   # deep navy
COMPARATOR_COL <- "#7A7A7A"   # charcoal
PANEL_RIBBON   <- c(
   "Protein-matched"      = "#C77669",   # muted red (from forest plot #BC3C29)
   "High vs. low protein" = "#5C90C3"    # muted blue (from forest plot #0072B5)
)

## 5. Plot helper ####
make_sankey <- function(alluv_df, panel_name) {
   
   # Subset to this panel; lock factor levels for consistent stacking order.
   d <- alluv_df %>%
      filter(Panel == panel_name) %>%
      mutate(Treatment  = factor(Treatment,  levels = trt_levels),
             Comparator = factor(Comparator, levels = comp_levels))
   
   # Per-category totals for the side labels.
   trt_totals  <- d %>% count(Treatment,  name = "n")
   comp_totals <- d %>% count(Comparator, name = "n")
   trt_lab  <- setNames(paste0(trt_totals$Treatment,  "  (", trt_totals$n, ")"),
                        as.character(trt_totals$Treatment))
   comp_lab <- setNames(paste0("(", comp_totals$n, ")  ", comp_totals$Comparator),
                        as.character(comp_totals$Comparator))
   
   panel_total <- nrow(d)
   ribbon_col  <- unname(PANEL_RIBBON[panel_name])
   
   # Visible x-range and bar positions used below. Pulled out as variables so
   # the title hjust below can be computed from them.
   XLIM <- c(-0.5, 7)
   X_LEFT  <- 1   # treatment bar
   X_RIGHT <- 5   # comparator bar
   
   # Center the panel title over the midpoint of the two bars (x = 3), not
   # over the visible x-range center (~4.5, which sits in the label area).
   title_hjust <- ( (X_LEFT + X_RIGHT) / 2 - XLIM[1] ) / ( XLIM[2] - XLIM[1] )
   
   # Aggregate to ONE row per (Treatment, Comparator) flow, weighted by the
   # number of studies on that path. Then pivot to long so we can use a
   # NUMERIC x-axis (the key change for spacing). Bars at x=1 and x=5 give
   # a 4-unit gap -- way wider than the 1-unit gap of discrete axis1/axis2.
   flow_long <- d %>%
      count(Treatment, Comparator, name = "Freq") %>%
      mutate(FlowID = row_number()) %>%
      tidyr::pivot_longer(cols = c(Treatment, Comparator),
                          names_to = "Axis", values_to = "Stratum") %>%
      mutate(AxisNum = ifelse(Axis == "Treatment", 1, 5),
             Stratum = factor(Stratum, levels = c(trt_levels, comp_levels)))
   
   ggplot(flow_long, aes(x = AxisNum, stratum = Stratum,
                         alluvium = FlowID, y = Freq)) +
      # Solid ribbons, with white separators. 
      geom_alluvium(fill = ribbon_col, alpha = 0.85, width = 0.30,
                    knot.pos = 0.4,
                    color = "white", linewidth = 0.4,   # thin separator between flows
                    decreasing = NA, reverse = TRUE) +
      # Node bars at x=1 (treatment, rust red) and x=5 (comparator, navy).
      geom_stratum(aes(fill = factor(AxisNum)), width = 0.30,
                   color = "white", linewidth = 0.4,    # thin separator between strata
                   decreasing = NA, reverse = TRUE, show.legend = FALSE) +
      scale_fill_manual(values = c("1" = TREATMENT_COL, "5" = COMPARATOR_COL),
                        guide = "none") +
      # Treatment labels: right-aligned, sit to the LEFT of x=1.
      geom_text(stat = "stratum", decreasing = NA, reverse = TRUE,
                data = function(d) subset(d, AxisNum == 1),
                aes(label = trt_lab[as.character(after_stat(stratum))]),
                hjust = 1, nudge_x = -0.30,
                size = 4, family = "sans", color = "#222222") +
      # Comparator labels: left-aligned, sit to the RIGHT of x=5.
      geom_text(stat = "stratum", decreasing = NA, reverse = TRUE,
                data = function(d) subset(d, AxisNum == 5),
                aes(label = comp_lab[as.character(after_stat(stratum))]),
                hjust = 0, nudge_x = 0.30,
                size = 4, family = "sans", color = "#222222",
                lineheight = 0.85) +
      # Column header labels drawn as annotations above each bar.
      annotate("text", x = 1, y = panel_total + 0.5, label = "TREATMENT",
               fontface = "bold", color = "#222222", size = 4) +
      annotate("text", x = 5, y = panel_total + 0.5, label = "COMPARATOR",
               fontface = "bold", color = "#222222", size = 4) +
      # x-range: 3 units left for treatment labels, 6 units right for the
      # longer comparator labels (e.g. "Soy / legumes / mushrooms").
      scale_x_continuous(limits = XLIM, expand = c(0, 0)) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.08))) +
      labs(title = paste0(panel_name, "  (n = ", panel_total, ")"),
           x = NULL, y = NULL) +
      theme_minimal(base_size = 12) +
      theme(
         plot.title       = element_text(face = "bold", color = "#000000",
                                         size = 14, hjust = title_hjust,
                                         margin = margin(0, 0, 2, 0)),
         axis.text.x      = element_blank(),
         axis.text.y      = element_blank(),
         axis.ticks       = element_blank(),
         panel.grid       = element_blank(),
         plot.margin      = margin(15, 5, 15, 5)
      )
}


## 6. Compose & save ####
p_left  <- make_sankey(alluv, "Protein-matched")
p_right <- make_sankey(alluv, "High vs. low protein")

final_plot <- (p_left | p_right) 
   #plot_annotation(
      #title = "Manipulated Dietary Fractions: Treatment \u2192 Comparator, split by protein matching",
      #theme = theme(plot.title = element_text(face = "bold", size = 15, margin = margin(0, 0, 10, 0)))

final_plot

ggsave(filename = file.path(output_dir, "Sankey Dietary Fractions.png"),
       plot     = final_plot,
       width    = 15, height = 7, dpi = 600, bg = "white")

message("Saved: sankey_dietary_fractions.png")


## Build a SEPARATE print-sized version for the PDF ####
# Define a print-specific maker that overrides XLIM and text sizes. Everything
# else (colors, data prep, layout logic) is identical to make_sankey().
make_sankey_print <- function(alluv_df, panel_name) {

   d <- alluv_df %>%
      filter(Panel == panel_name) %>%
      mutate(Treatment  = factor(Treatment,  levels = trt_levels),
             Comparator = factor(Comparator, levels = comp_levels))

   trt_totals  <- d %>% count(Treatment,  name = "n")
   comp_totals <- d %>% count(Comparator, name = "n")
   trt_lab  <- setNames(paste0(trt_totals$Treatment,  "  (", trt_totals$n, ")"),
                        as.character(trt_totals$Treatment))
   comp_lab <- setNames(paste0("(", comp_totals$n, ")  ", comp_totals$Comparator),
                        as.character(comp_totals$Comparator))

   panel_total <- nrow(d)
   ribbon_col  <- unname(PANEL_RIBBON[panel_name])

   # PRINT-SPECIFIC: tighter x-range and smaller text.
   XLIM    <- c(-1.5, 7.5)        # was c(-2, 9)
   X_LEFT  <- 1
   X_RIGHT <- 5
   
   title_hjust <- ( (X_LEFT + X_RIGHT) / 2 - XLIM[1] ) / ( XLIM[2] - XLIM[1] )

   flow_long <- d %>%
      count(Treatment, Comparator, name = "Freq") %>%
      mutate(FlowID = row_number()) %>%
      tidyr::pivot_longer(cols = c(Treatment, Comparator),
                          names_to = "Axis", values_to = "Stratum") %>%
      mutate(AxisNum = ifelse(Axis == "Treatment", 1, 5),
             Stratum = factor(Stratum, levels = c(trt_levels, comp_levels)))

   ggplot(flow_long, aes(x = AxisNum, stratum = Stratum,
                          alluvium = FlowID, y = Freq)) +
      geom_alluvium(fill = ribbon_col, alpha = 0.85, width = 0.25,
                    knot.pos = 0.4,
                    color = "white", linewidth = 0.3,    # thinner separator for print
                    decreasing = NA, reverse = TRUE) +
      geom_stratum(aes(fill = factor(AxisNum)), width = 0.25,
                   color = "white", linewidth = 0.3,
                   decreasing = NA, reverse = TRUE, show.legend = FALSE) +
      scale_fill_manual(values = c("1" = TREATMENT_COL, "5" = COMPARATOR_COL),
                        guide = "none") +
      # Smaller text for print: size 2.8 (was 3.8).
      geom_text(stat = "stratum", decreasing = NA, reverse = TRUE,
                data = function(d) subset(d, AxisNum == 1),
                aes(label = trt_lab[as.character(after_stat(stratum))]),
                hjust = 1, nudge_x = -0.20,
                size = 2.7, family = "sans", color = "#222222") +
      geom_text(stat = "stratum", decreasing = NA, reverse = TRUE,
                data = function(d) subset(d, AxisNum == 5),
                aes(label = comp_lab[as.character(after_stat(stratum))]),
                hjust = 0, nudge_x = 0.20,
                size = 2.7, family = "sans", color = "#222222",
                lineheight = 0.85) +
      # Smaller column headers too: size 3 (was 4).
      annotate("text", x = X_LEFT,  y = panel_total + 0.5, label = "TREATMENT",
               fontface = "bold", color = "#444444", size = 3) +
      annotate("text", x = X_RIGHT, y = panel_total + 0.5, label = "COMPARATOR",
               fontface = "bold", color = "#444444", size = 3) +
      scale_x_continuous(limits = XLIM, expand = c(0, 0)) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.10))) +
      labs(title = paste0(panel_name, "  (n = ", panel_total, ")"),
           x = NULL, y = NULL) +
      theme_minimal(base_size = 9) +
      theme(
         plot.title  = element_text(face = "bold", color = "#000000",
                                    size = 10, hjust = title_hjust,
                                    margin = margin(0, 0, 2, 0)),
         axis.text.x = element_blank(),
         axis.text.y = element_blank(),
         axis.ticks  = element_blank(),
         panel.grid  = element_blank(),
         plot.margin = margin(2, 4, 8, 4)
      )
}

p_left_print  <- make_sankey_print(alluv, "Protein-matched")
p_right_print <- make_sankey_print(alluv, "High vs. low protein")

final_plot_print <- (p_left_print | p_right_print) &
   theme(plot.margin = margin(8, 2, 8, 2))

final_plot_print

ggsave(filename = file.path(output_dir, "Sankey Dietary Fractions.pdf"),
       plot     = final_plot_print,
       width    = 8, height = 3.75, device = cairo_pdf, bg = "white")

message("Saved: sankey_dietary_fractions.pdf")



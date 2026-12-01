# meat-body-composition-srma-2026

**Systematic review and meta-analysis: effects of meat consumption on body size, composition, and skeletal muscle outcomes in adults**

Peregoy JA, Fleming RA, Leidy HJ, Fleming SA | Traverse Science | 2026

This repository holds the data and R code behind the systematic review and meta-analysis "Weighing the evidence on meat consumption and body composition: A systematic review and meta-analysis of controlled trials on body weight, adiposity, and lean mass" (PROSPERO CRD42024605479).

**Current version: v1.1.0 (December 2026).** It reproduces the revised manuscript. Version v1.0.0 (June 2026) reproduces the version first submitted to the journal. See "Changes in v1.1.0" below.

---

## Repository structure

```
meat-body-composition-srma-2026/
├── data/
│   ├── Meat_Extraction_Database.xlsx   # Extracted data from the 15 included publications
│   └── Meat_Analytic_Dataset.xlsx      # Analysis-ready dataset (written by the cleaning script)
├── scripts/
│   ├── Creation_of_Meat_Analytic_Dataset.R   # Cleaning and harmonization; writes the analytic dataset
│   ├── Analysis_Meat_SRMA.R                  # Pooled, subgroup, and sensitivity analyses; publication bias
│   ├── Sensitivity_Correlation.R             # Re-runs both scripts with within-subject r = 0.70 and 0.95
│   ├── Sensitivity_ITT_PP.R                  # Intention-to-treat values for Griffin 2013 and Magkos 2022
│   ├── Sensitivity_Summary.R                 # Supplementary Table 5 and Supplementary Figures 2 and 15
│   ├── Summary Forest Plots.R                # Figure 6
│   ├── Subgroup_Heat_Map.R                   # Figure 7 and Supplementary Figure 16
│   ├── Dietary Descriptives.R                # Figures 3 and 4
│   ├── RoB Figures.R                         # Figure 5 and Supplementary Figure 1
│   ├── RoB_Reaudit_Helpers.R                 # Risk of bias helpers (ROBINS-I domains; re-assessment step)
│   ├── Excel_Output_Helpers.R                # Writes formatted Excel output
│   └── Sensitivity_Output_Helpers.R          # Shared helpers for the sensitivity scripts
├── Data_Dictionary.docx   # Variables in the extraction database and the analytic dataset
├── .zenodo.json           # Zenodo metadata
├── .gitignore
├── LICENSE
└── README.md
```

The `output/` and `figures/` folders are not under version control. The scripts create them when run.

---

## Requirements

- R 4.2 or later.
- Main analysis: `meta`, `metafor`, `dplyr`, `tidyr`, `purrr`, `tibble`, `stringr`, `readxl`, `openxlsx`, `writexl`, `janitor`, `ggplot2`, `scales`, `magick`.
- `dmetar` (installed from GitHub by the analysis script) is used for outlier screening only. If it is not available, that step is skipped and no other result changes.
- The figure scripts load further plotting packages, listed at the top of each script.

---

## Reproducing the analysis

1. Clone the repository and set the working directory to its root folder.
   ```bash
   git clone https://github.com/jennifer-traverse/meat-body-composition-srma-2026.git
   cd meat-body-composition-srma-2026
   ```
2. Run `scripts/Creation_of_Meat_Analytic_Dataset.R`. It reads `data/Meat_Extraction_Database.xlsx` and writes `data/Meat_Analytic_Dataset.xlsx`.
3. Run `scripts/Analysis_Meat_SRMA.R`. Results are written to `output/results/<timestamp>/Model output/All_Results.xlsx`, with forest, funnel, and Baujat plots in the same folder.
4. For the sensitivity summary, run `scripts/Sensitivity_Correlation.R` and `scripts/Sensitivity_ITT_PP.R`, then `scripts/Sensitivity_Summary.R`.
5. For the figures, run the figure scripts listed above. They read the newest run in `output/results/`.

Steps 2 and 3 were run from a clean copy of this release before it was published. The analytic dataset and every sheet of `All_Results.xlsx` matched the authors' reference run exactly.

---

## Changes in v1.1.0

Changes made during peer review. The revised manuscript and the response to reviewers describe them in full.

- **Time windows for phased trials.** Benassi-Evans 2009 (0 to 52 weeks) and Poddar 2013 (0 to 12 months) both use the longest period in which meat intake differed between arms. The weight-loss phase alone is a sensitivity analysis.
- **Completers data.** Griffin 2013 and Magkos 2022 both use completers data, with intention-to-treat values as a sensitivity analysis.
- **Risk of bias.** Domain 1 was re-assessed for the publications first rated low risk, and Domains 2 and 3 for Magkos 2022. The extraction database in this release carries the revised ratings (Review Data and RoB Ratings sheets). ROBINS-I for Yamashita 1998 now rates all seven domains.
- **New sensitivity analyses.** Within-subject correlations of 0.70 and 0.95, intention-to-treat values, exclusion of trials at high risk of bias, and Hartung-Knapp intervals for outcomes with fewer than five trials.
- **Subgroups.** The sex subgroup groups trials by the percentage of women enrolled (mostly female, more than 60%; balanced, 40% to 60%; mostly male, less than 40%), as in Figure 2. The age subgroup uses the primary report of each trial. A subgroup for red meat in the background diet was added to Figure 7.
- **Figures.** Figure 4 counts each trial once. Figure 7 and the supplementary heat map are built in R.
- **Code.** The scripts no longer depend on the authors' folder path. A comment that described the thigh muscle outcomes as SMD was corrected (they are pooled as mean differences in percent change).

---

## Citation

Please cite the concept DOI, which always resolves to the latest version:

> Peregoy JA, Fleming RA, Leidy HJ, Fleming SA. (2026). *meat-body-composition-srma-2026: R scripts and dataset for systematic review and meta-analysis of meat consumption and body composition outcomes in adults*. Zenodo. https://doi.org/10.5281/zenodo.21031102

To cite a specific version, use the version DOI shown on its Zenodo record (v1.0.0: https://doi.org/10.5281/zenodo.21031103).

```bibtex
@software{meat_body_composition_srma_2026,
  author    = {Peregoy, Jennifer A. and Fleming, Rachel A. and Leidy, Heather J. and Fleming, Stephen A.},
  title     = {meat-body-composition-srma-2026},
  year      = {2026},
  publisher = {Zenodo},
  doi       = {10.5281/zenodo.21031102},
  url       = {https://doi.org/10.5281/zenodo.21031102}
}
```

---

## License

This work is licensed under a [Creative Commons Attribution 4.0 International License](LICENSE) (CC BY 4.0). You may share and adapt it for any purpose, provided appropriate credit is given.

---

## Contact

For questions, open an issue or contact the corresponding author, Jennifer A. Peregoy (Traverse Science).

#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# SENSITIVITY OUTPUT HELPERS (shared)
# Meat SRMA | Traverse Science | added 13 Nov 2026
# Last updated: 13 Nov 2026
#
# PURPOSE: each sensitivity analysis is one analysis, so its output belongs in
# one folder (Jenn Peregoy, 13 Nov 2026). A driver runs the full pipeline once
# per scenario into a temporary _staging folder, then calls
# combine_sensitivity_output() to gather everything into the analysis folder:
#   - every All_Results.xlsx sheet, stacked across scenarios with a Scenario
#     column, returned so the driver can write ONE results workbook
#   - the rebuilt analytic datasets, one sheet per scenario, in ONE workbook
#   - any plots the runs made, in the same subfolders as a normal run, with
#     the scenario label in the file name. The drivers now set
#     skip_plots_override = TRUE (model output only), so normally there are none.
# The _staging folder is deleted at the end, only after everything was copied.
#
# USED BY: Sensitivity_Correlation.R and Sensitivity_ITT_PP.R
# (both call source('scripts/Sensitivity_Output_Helpers.R')). Not run on its own.
#
# Everything here writes only inside the sensitivity folder under output/.
# It never reads or writes data/ or output/results/.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


# 1. NEW ANALYSIS FOLDER ####
# One timestamped folder per sensitivity run, with a _staging subfolder for the
# per-scenario pipeline runs. Returns both paths.
new_sensitivity_folder <- function(root) {
  out_dir <- file.path(root, format(Sys.time(), "%Y%m%d-%H%M"))
  staging <- file.path(out_dir, "_staging")
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  list(out_dir = out_dir, staging = staging)
}


# 2. NEWEST ANALYSIS FOLDER ####
# Used by later scripts (for example Sensitivity_Summary.R) to find the most
# recent sensitivity run. Only folders named like 20261113-1015 count.
newest_sensitivity_folder <- function(root) {
  d <- list.dirs(root, recursive = FALSE, full.names = FALSE)
  d <- sort(d[grepl("^\\d{8}-\\d{4}$", d)])
  if (!length(d)) stop("No sensitivity run folder found in ", root,
                       ". Run its driver first.")
  file.path(root, tail(d, 1))
}


# 3. STACK ONE SHEET ACROSS SCENARIOS ####
# Reads the same sheet from each scenario's All_Results.xlsx and stacks them,
# with Scenario as the first column. A column can come back as a different
# type in different runs (for example all-NA logical in one, text in the
# other); those columns are made text so the rows can be stacked.
stack_sheet <- function(paths, sheet) {
  parts <- lapply(names(paths), function(lab) {
    df <- readxl::read_excel(paths[[lab]], sheet = sheet)
    tibble::add_column(df, Scenario = lab, .before = 1)
  })
  types <- lapply(parts, function(df) vapply(df, function(x) class(x)[1], character(1)))
  all_cols <- unique(unlist(lapply(parts, names)))
  clash <- all_cols[vapply(all_cols, function(cl) {
    length(unique(unlist(lapply(types, function(t) if (cl %in% names(t)) t[[cl]])))) > 1
  }, logical(1))]
  if (length(clash)) {
    parts <- lapply(parts, function(df) {
      dplyr::mutate(df, dplyr::across(dplyr::any_of(clash), as.character))
    })
  }
  dplyr::bind_rows(parts)
}


# 4. COMBINE THE SCENARIO RUNS INTO THE ANALYSIS FOLDER ####
# runs:         named list, one element per scenario label, each with
#               $run_dir (the staging run folder) and $dataset (its dataset)
# out_dir:      the analysis folder from new_sensitivity_folder()
# dataset_file: file name for the combined dataset workbook
# Returns the stacked results sheets, named "Full_<sheet>", for the driver to
# write into its single results workbook.
combine_sensitivity_output <- function(runs, out_dir, dataset_file) {

  ## 4a. Results: every All_Results sheet, stacked across scenarios ####
  res_paths <- vapply(runs, function(r) file.path(r$run_dir, "Model output", "All_Results.xlsx"),
                      character(1))
  missing <- res_paths[!file.exists(res_paths)]
  if (length(missing)) stop("Missing results workbook(s):\n", paste(missing, collapse = "\n"))
  sheets <- readxl::excel_sheets(res_paths[[1]])
  full <- lapply(sheets, function(s) stack_sheet(res_paths, s))
  names(full) <- paste0("Full_", sheets)

  ## 4b. Datasets: one workbook, one sheet per scenario ####
  ds <- lapply(runs, function(r) readxl::read_excel(r$dataset, sheet = 1, guess_max = 10000))
  write_formatted_workbook(ds, path = file.path(out_dir, dataset_file), format_numbers = FALSE)

  ## 4c. Plots: same subfolders as a normal run, scenario label in the name ####
  n_copied <- 0
  for (lab in names(runs)) {
    files <- list.files(runs[[lab]]$run_dir, recursive = TRUE, full.names = FALSE)
    files <- files[!grepl("^Model output/", files)]          # results are in 4a
    for (f in files) {
      ext  <- tools::file_ext(f)
      stem <- if (nzchar(ext)) sub(paste0("\\.", ext, "$"), "", f) else f
      dest <- file.path(out_dir, paste0(stem, "_", lab, if (nzchar(ext)) paste0(".", ext) else ""))
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      if (!file.copy(file.path(runs[[lab]]$run_dir, f), dest, overwrite = FALSE)) {
        stop("Could not copy ", f, " for ", lab, " (does ", dest, " already exist?)")
      }
      n_copied <- n_copied + 1
    }
  }
  if (n_copied) message("Copied ", n_copied, " plot files into ", out_dir)

  ## 4d. Remove the staging folder, now that everything is copied ####
  staging <- file.path(out_dir, "_staging")
  if (dir.exists(staging)) unlink(staging, recursive = TRUE)
  # OneDrive can hold on to files it is still syncing, so the folder may
  # survive. Everything needed has been copied out by now, so say so and go on.
  if (dir.exists(staging)) {
    message("Note: could not fully remove ", staging,
            " (OneDrive may still be syncing it). Nothing in it is needed; delete it in Finder.")
  }

  full
}

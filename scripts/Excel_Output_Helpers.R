#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# EXCEL OUTPUT HELPERS (shared)
# Meat SRMA | Traverse Science | added 20 Oct 2026
# Last updated: 20 Oct 2026
#
# PURPOSE: one place for how scripts write Excel files, so every workbook
# comes out formatted the same way and is checked after saving.
#   write_formatted_workbook(): styled frozen header, readable widths,
#     3-decimal numbers, and shading where the 95% CI excludes zero
#   repair_xlsx_links(): removes links to missing parts that some openxlsx
#     versions write, so Excel opens the file without a repair prompt
#   check_xlsx_integrity(): warns if a saved workbook still links to missing parts
#
# USED BY: Creation_of_Meat_Analytic_Dataset.R and Analysis_Meat_SRMA.R
# (both call source('scripts/Excel_Output_Helpers.R')). Not run on its own.
#
# openxlsx is used only to CREATE new files. Never use it to re-save the
# master database: it corrupts that workbook.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


# 1. FORMATTED WORKBOOK WRITER ####
# Writes every results table to ONE workbook, already formatted:
#   - styled, frozen header row and readable column widths
#   - 3 decimals for estimates, intervals, I2, and p values; whole numbers for k and n
#   - shaded estimate/CI/p cells where the 95% CI excludes zero (p < 0.05), and
#     shaded Egger/Begg p values < 0.05. Shading is a reading aid only: interpret
#     the estimate, interval, and exact p together (see Statistical reporting).
# openxlsx is used here only to CREATE a new file. Never use it to re-save the
# master database (it corrupts that workbook).
# format_numbers = FALSE leaves numbers as stored (used for the analytic
# dataset, where IDs such as PMID and year must not show decimals).
write_formatted_workbook <- function(sheets, path, notes = NULL, format_numbers = TRUE) {
  wb <- openxlsx::createWorkbook()
  hdr   <- openxlsx::createStyle(textDecoration = "bold", fontColour = "#FFFFFF",
                                 fgFill = "#0E6B7A", halign = "center",
                                 valign = "center", wrapText = TRUE,
                                 border = "Bottom")
  dec3  <- openxlsx::createStyle(numFmt = "0.000")
  whole <- openxlsx::createStyle(numFmt = "0")
  shade <- openxlsx::createStyle(fgFill = "#E0EAE5", textDecoration = "bold")

  if (!is.null(notes)) sheets <- c(list(Notes = notes), sheets)

  for (nm in names(sheets)) {
    df <- as.data.frame(sheets[[nm]])
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, df, headerStyle = hdr)
    openxlsx::freezePane(wb, nm, firstRow = TRUE)
    if (nrow(df) == 0) next
    rows <- seq_len(nrow(df)) + 1

    # Number formats by column type
    for (j in seq_along(df)) {
      if (!format_numbers || !is.numeric(df[[j]])) next
      is_count <- grepl("^(k|k\\.study|n|n_total|studies_dropped)(_|$)", names(df)[j])
      openxlsx::addStyle(wb, nm, if (is_count) whole else dec3,
                         rows = rows, cols = j, gridExpand = TRUE, stack = TRUE)
    }

    # Shade estimate/CI/p where the 95% CI excludes zero, for each column suffix
    lo_cols <- grep("^CI_Lower", names(df), value = TRUE)
    for (lo in lo_cols) {
      suf <- sub("^CI_Lower", "", lo)
      hi  <- paste0("CI_Upper", suf)
      if (!hi %in% names(df)) next
      excl <- which(!is.na(df[[lo]]) & !is.na(df[[hi]]) &
                      (df[[lo]] > 0 | df[[hi]] < 0))
      cols <- match(intersect(paste0(c("Effect", "CI_Lower", "CI_Upper", "P.random"), suf),
                              names(df)), names(df))
      if (length(excl) && length(cols))
        openxlsx::addStyle(wb, nm, shade, rows = excl + 1, cols = cols,
                           gridExpand = TRUE, stack = TRUE)
    }

    # Shade publication-bias p values < 0.05
    for (pc in intersect(c("Egger_p", "Begg_p"), names(df))) {
      hit <- which(!is.na(df[[pc]]) & df[[pc]] < 0.05)
      if (length(hit))
        openxlsx::addStyle(wb, nm, shade, rows = hit + 1, cols = match(pc, names(df)),
                           stack = TRUE)
    }

    # Readable widths: fit the longer of header or content, capped at 45 characters
    widths <- vapply(seq_along(df), function(j) {
      w <- max(nchar(names(df)[j]),
               suppressWarnings(max(nchar(format(df[[j]])), na.rm = TRUE)), na.rm = TRUE)
      min(max(w + 2, 8), 45)
    }, numeric(1))
    openxlsx::setColWidths(wb, nm, cols = seq_along(df), widths = widths)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  repair_xlsx_links(path)      # remove links to parts openxlsx never wrote
  check_xlsx_integrity(path)   # confirm nothing is still missing
}

# 2. INTEGRITY CHECK FOR WRITTEN WORKBOOKS ####
# Some openxlsx versions write internal links to parts that are not in the file
# (seen with openxlsx 4.2.5.2). repair_xlsx_links() (section 3) removes them.
# This check runs afterward, lists every internal link in the file, and warns
# if any target is still missing, so a damaged file is caught at run time.
check_xlsx_integrity <- function(path) {
  parts <- utils::unzip(path, list = TRUE)$Name
  rels  <- grep("_rels/[^/]*\\.rels$", parts, value = TRUE)
  tmp   <- tempfile("xlsxcheck"); dir.create(tmp)
  utils::unzip(path, files = rels, exdir = tmp)
  resolve <- function(base, target) {
    segs <- c(if (nzchar(base) && base != ".") strsplit(base, "/")[[1]],
              strsplit(target, "/")[[1]])
    out <- character(0)
    for (g in segs) {
      if (g == "..") out <- head(out, -1) else if (g != ".") out <- c(out, g)
    }
    paste(out, collapse = "/")
  }
  missing <- character(0)
  for (r in rels) {
    x  <- paste(readLines(file.path(tmp, r), warn = FALSE), collapse = "")
    tg <- regmatches(x, gregexpr('Target="[^"]+"', x))[[1]]
    tg <- sub('^Target="([^"]+)"$', "\\1", tg)
    tg <- tg[!grepl("^[a-z]+:", tg)]                 # skip external links
    base <- dirname(dirname(r))                       # folder the .rels describes
    full <- ifelse(startsWith(tg, "/"), sub("^/", "", tg),
                   vapply(tg, function(t) resolve(base, t), character(1)))
    missing <- c(missing, full[!full %in% parts])
  }
  unlink(tmp, recursive = TRUE)
  if (length(missing)) {
    warning("Workbook ", basename(path), " links to ", length(missing),
            " missing internal part(s), e.g. ", missing[1],
            " after the automatic repair. Excel may offer to repair it. Tell Jenn. ",
            "openxlsx version: ", as.character(utils::packageVersion("openxlsx")),
            call. = FALSE)
  } else {
    message("Workbook check passed: ", basename(path))
  }
  invisible(missing)
}

# 3. REPAIR BROKEN INTERNAL LINKS IN WRITTEN WORKBOOKS ####
# openxlsx (seen in 4.2.5.2) registers a drawing for every worksheet but never
# writes the drawing files. The workbook then lists parts that do not exist,
# and Excel may offer to "repair" it. This step removes only those dangling
# entries. Cell values, formats, and sheet order are untouched.
# Runs on files this project's scripts CREATE. Never run it on the master
# database or any workbook edited by hand.
repair_xlsx_links <- function(path) {
  # Unpack the workbook (an .xlsx file is a zip archive of XML parts)
  tmp <- tempfile("xlsxfix"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)
  parts <- list.files(tmp, recursive = TRUE, all.files = TRUE)

  # Turn a link written relative to a folder into a path inside the archive
  resolve <- function(base, target) {
    if (startsWith(target, "/")) return(sub("^/", "", target))
    segs <- c(if (nzchar(base) && base != ".") strsplit(base, "/")[[1]],
              strsplit(target, "/")[[1]])
    out <- character(0)
    for (g in segs) {
      if (g == "..") out <- head(out, -1) else if (g != ".") out <- c(out, g)
    }
    paste(out, collapse = "/")
  }

  n_removed <- 0

  # Step 1: drop links (in each .rels file) whose target part is missing
  rels <- grep("_rels/[^/]*\\.rels$", parts, value = TRUE)
  for (r in rels) {
    f    <- file.path(tmp, r)
    x    <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "")
    base <- dirname(dirname(r))                      # folder this .rels describes
    tags <- regmatches(x, gregexpr("<Relationship [^>]*/>", x))[[1]]
    for (tg in tags) {
      if (grepl('TargetMode="External"', tg)) next   # web links are not parts
      target <- sub('.*Target="([^"]+)".*', "\\1", tg)
      if (!resolve(base, target) %in% parts) {
        x <- sub(tg, "", x, fixed = TRUE)
        n_removed <- n_removed + 1
      }
    }
    writeLines(x, f, useBytes = TRUE)
  }

  # Step 2: drop content-type entries for parts that are missing
  ct <- file.path(tmp, "[Content_Types].xml")
  x  <- paste(readLines(ct, warn = FALSE, encoding = "UTF-8"), collapse = "")
  overrides <- regmatches(x, gregexpr("<Override [^>]*/>", x))[[1]]
  for (ov in overrides) {
    part <- sub('.*PartName="/([^"]+)".*', "\\1", ov)
    if (!part %in% parts) {
      x <- sub(ov, "", x, fixed = TRUE)
      n_removed <- n_removed + 1
    }
  }
  writeLines(x, ct, useBytes = TRUE)

  # Step 3: re-pack only if something changed. [Content_Types].xml goes first,
  # as the file format expects. The zip package is already installed with openxlsx.
  if (n_removed > 0) {
    ordered <- c("[Content_Types].xml", setdiff(parts, "[Content_Types].xml"))
    zip::zip(zipfile = normalizePath(path), files = ordered, root = tmp,
             mode = "mirror")
    message("Workbook repaired: removed ", n_removed,
            " link(s) to missing parts in ", basename(path))
  }
  invisible(n_removed)
}

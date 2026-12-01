#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# RISK OF BIAS RE-AUDIT HELPERS (revision R1, Reviewer 1 comment R1.4)
# Meat SRMA | Traverse Science | Peregoy JA, Fleming RA, Leidy HJ, Fleming SA
# Created: 19 Nov 2026
#
# PURPOSE: applies the revised RoB 2 ratings from the R1 re-audit workbook to
# the 'Review Data' sheet IN MEMORY, so every script that reads RoB ratings
# uses the same revised values. The master database is never changed.
#
# USED BY: scripts/RoB Figures.R (Figure 5; ROBINS-I figure via section 5)
#          scripts/Creation_of_Meat_Analytic_Dataset.R (overall_ro_b, which
#          defines the high risk of bias sensitivity analysis)
#
# INPUT:  ../Meat_RoB_Reaudit_R1.xlsx (internal only, next to the master).
#         The workbook is not part of the public release. From v1.1.0 the
#         public data/Meat_Extraction_Database.xlsx already carries the revised
#         ratings (written by scripts/Build_Public_Extraction_Export.R with this
#         same helper), so in a public clone the re-audit step is skipped.
#           Sheet 'Domain 1'     : columns 'Your D1a judgment' and
#                                  'Your D1b judgment (cluster only)'
#           Sheet 'Magkos D2-D3' : judgments in cells D20 (D2) and D21 (D3)
#
# DECISIONS (Jenn Peregoy, 17 to 19 Nov 2026):
#   - Scope: Domain 1 re-audited for the 7 publications originally rated Low
#     in Domain 1; Domains 2 and 3 re-audited for Magkos 2022.
#   - Single rater (JAP). The second rater was unavailable, so the judgments
#     are read from the rater sheets. The 'Consensus' sheet is not used.
#   - Revised overall rating = the worst of the original overall rating and
#     every revised domain rating. The re-audit can raise an overall rating
#     but never lower it, so any original judgment that set the overall above
#     its worst domain is kept.
#
# HOW TO USE: source("scripts/RoB_Reaudit_Helpers.R"), then
#   review <- apply_rob_reaudit(review, find_rob_reaudit_file())
# where 'review' is the Review Data sheet as read by readxl, BEFORE
# janitor::clean_names(). Section headers appear in the RStudio outline.
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 1. CONSTANTS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# RoB 2 judgments, ordered from best to worst. The order is used to find the
# worst rating across domains.
rob2_judgment_levels <- c("Low", "Some concerns", "High")

# Review Data column names (raw names, before clean_names()) for each domain
rob2_review_cols <- c(
  D1a     = "D1a, randomization",
  D1b     = "D1b, timing of recruitment (cluster)",
  D2      = "D2, deviations from intended intervention",
  D3      = "D3, missing outcome data",
  D4      = "D4, measurement of the outcome",
  D5      = "D5, selection of the reported result",
  Overall = "Overall RoB"
)

# Companion reports of the same trial share one randomization process, so
# their Domain 1 ratings must match after the re-audit
rob2_companion_pairs <- list(
  c("Leidy 2007", "Campbell 2010"),
  c("Haub 2002",  "Wells 2003")
)


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 2. SMALL HELPERS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

## 2a. Locate the re-audit workbook ####
# Internal: the workbook sits next to the master database, one folder up.
# Public release (from v1.1.0): the workbook is not shipped, and the public
# extraction database already holds the revised ratings, so return NULL and
# let apply_rob_reaudit() leave the ratings as they are. If the master is
# present but the workbook is not, stop: silently skipping the re-audit there
# would reproduce the old ratings.
find_rob_reaudit_file <- function() {
  internal <- "../Meat_RoB_Reaudit_R1.xlsx"
  if (file.exists(internal)) return(internal)
  public_db <- "data/Meat_Extraction_Database.xlsx"
  if (!file.exists("../Meat BW database.xlsx") && file.exists(public_db)) {
    message("Risk of bias: using the revised ratings already in ", public_db,
            " (public release; re-audit workbook not needed).")
    return(NULL)
  }
  stop("Risk of bias re-audit workbook not found: ", internal)
}

## 2b. Clean one column of judgments ####
# Blank cells and "NA" / "N/a" mean "not re-audited". Anything else must be
# an RoB 2 judgment; a typo stops the run instead of being read as missing.
clean_rob_judgment <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x) | x %in% c("", "NA", "N/a", "N/A")] <- NA_character_
  bad <- !is.na(x) & !(x %in% rob2_judgment_levels)
  if (any(bad)) {
    stop("Unrecognized risk of bias judgment(s) in the re-audit workbook: ",
         paste(unique(x[bad]), collapse = ", "),
         ". Use Low, Some concerns, or High.")
  }
  x
}

## 2c. Worst judgment across several values ####
# Ignores values that are not RoB 2 judgments (for example "N/a" in D1b for
# trials that are not cluster randomized). Returns NA if none are judgments.
worst_rob_judgment <- function(x) {
  x <- x[x %in% rob2_judgment_levels]
  if (!length(x)) return(NA_character_)
  rob2_judgment_levels[max(match(x, rob2_judgment_levels))]
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 3. READ THE RE-AUDIT JUDGMENTS ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# Returns one row per revised rating: Citation, Domain (D1a, D1b, D2, D3),
# and Revised. Rows the rater left blank are dropped.
read_rob_reaudit <- function(path) {

  ## 3a. Domain 1 sheet: D1a and D1b judgments typed by the rater ####
  # The typed judgments are read, not the formula column "Revised D1", so the
  # result does not depend on Excel having recalculated the workbook.
  d1 <- readxl::read_excel(path, sheet = "Domain 1") %>%
    dplyr::transmute(
      Citation = trimws(Citation),
      D1a      = clean_rob_judgment(`Your D1a judgment`),
      D1b      = clean_rob_judgment(`Your D1b judgment (cluster only)`)
    ) %>%
    tidyr::pivot_longer(c(D1a, D1b), names_to = "Domain", values_to = "Revised") %>%
    dplyr::filter(!is.na(Revised))

  ## 3b. Magkos 2022 sheet: Domain 2 and Domain 3 judgments ####
  # The judgment table sits in A19:E21 (header row 19; D2 in row 20, D3 in 21)
  magkos <- readxl::read_excel(path, sheet = "Magkos D2-D3", range = "A19:E21") %>%
    dplyr::transmute(
      Citation = "Magkos 2022",
      Domain   = trimws(Domain),
      Revised  = clean_rob_judgment(`Your judgment`)
    ) %>%
    dplyr::filter(!is.na(Revised))

  ## 3c. Combine and check ####
  out <- dplyr::bind_rows(d1, magkos)
  if (!all(out$Domain %in% c("D1a", "D1b", "D2", "D3"))) {
    stop("Unexpected domain label in the 'Magkos D2-D3' sheet (expected D2 and D3).")
  }
  if (anyDuplicated(out[, c("Citation", "Domain")])) {
    stop("The re-audit workbook has more than one judgment for the same trial and domain.")
  }
  out
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 4. APPLY THE RE-AUDIT TO REVIEW DATA ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#

# review: the 'Review Data' sheet with its raw column names.
# Returns the same data frame with revised domain and overall ratings. A table
# of every changed rating is attached as attr(, "rob_reaudit_log") and printed.
apply_rob_reaudit <- function(review, path) {

  # Public release: ratings in the extraction database are already revised
  if (is.null(path)) return(review)

  ## 4a. Read the judgments and check the trials exist ####
  revised <- read_rob_reaudit(path)
  missing_trials <- setdiff(unique(revised$Citation), unique(review$Citation))
  if (length(missing_trials)) {
    stop("Re-audit trial(s) not found in Review Data: ",
         paste(missing_trials, collapse = ", "))
  }

  ## 4b. Record the original ratings, one row per trial ####
  # Review Data has several rows for some trials; their RoB columns are
  # identical, so the first row per trial stands for the trial.
  audited <- unique(revised$Citation)
  original <- review[review$Citation %in% audited, c("Citation", unname(rob2_review_cols))]
  original <- original[!duplicated(original$Citation), ]

  ## 4c. Write the revised domain ratings into every row of each trial ####
  for (i in seq_len(nrow(revised))) {
    col  <- rob2_review_cols[[revised$Domain[i]]]
    rows <- review$Citation == revised$Citation[i]
    review[[col]][rows] <- revised$Revised[i]
  }

  ## 4d. Recompute the overall rating for re-audited trials ####
  # Worst of the ORIGINAL overall rating and every domain rating after the
  # re-audit, so the re-audit can raise but never lower an overall rating
  domain_cols  <- unname(rob2_review_cols[c("D1a", "D1b", "D2", "D3", "D4", "D5")])
  overall_col  <- rob2_review_cols[["Overall"]]
  rows_audited <- which(review$Citation %in% audited)
  review[[overall_col]][rows_audited] <- vapply(rows_audited, function(r) {
    worst_rob_judgment(unlist(review[r, c(overall_col, domain_cols)]))
  }, character(1))

  ## 4e. Companion reports must share one Domain 1 rating ####
  d1_of <- function(cit) {
    r <- review[review$Citation == cit, , drop = FALSE][1, ]
    worst_rob_judgment(unlist(r[, unname(rob2_review_cols[c("D1a", "D1b")])]))
  }
  for (pair in rob2_companion_pairs) {
    if (all(pair %in% review$Citation) && !identical(d1_of(pair[1]), d1_of(pair[2]))) {
      stop("Companion reports ", pair[1], " and ", pair[2],
           " have different Domain 1 ratings after the re-audit.")
    }
  }

  ## 4f. Build and print the change log ####
  after <- review[review$Citation %in% audited, c("Citation", unname(rob2_review_cols))]
  after <- after[!duplicated(after$Citation), ]
  log <- purrr::map_dfr(names(rob2_review_cols), function(dom) {
    col <- rob2_review_cols[[dom]]
    tibble::tibble(
      Citation = original$Citation,
      Domain   = dom,
      Original = as.character(original[[col]]),
      Revised  = as.character(after[[col]][match(original$Citation, after$Citation)])
    )
  }) %>%
    # keep only ratings that changed (identical() treats NA = NA as unchanged)
    dplyr::filter(!purrr::map2_lgl(Original, Revised, identical)) %>%
    dplyr::arrange(Citation, Domain)

  message("Risk of bias re-audit applied from ", path, " (", length(audited),
          " trials re-audited; ", nrow(log), " ratings changed):")
  print(as.data.frame(log), row.names = FALSE)

  attr(review, "rob_reaudit_log") <- log
  review
}


#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# 5. ROBINS-I RE-AUDIT: YAMASHITA 1998 (added 19 Nov 2026) ####
#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#~#
# Why: the master 'ROBINS-I Yamashita 1998' sheet rates six domains. ROBINS-I
# has seven; "bias due to deviations from intended interventions" was never
# rated. The master also rates missing data Low ("36 allocated and 36
# completed"), but the paper reports 43 women recruited and 36 completing.
# Decisions (Jenn Peregoy, 19 Nov 2026; single rater, JAP, as for the RoB 2
# re-audit). The master sheet is not changed; these ratings are applied in
# memory, like the RoB 2 re-audit above.

# ROBINS-I judgments, ordered from best to worst ("No information" is not
# ranked and is ignored when the worst domain is found)
robins_judgment_levels <- c("Low", "Moderate", "Serious", "Critical")

# Domain order of the ROBINS-I tool (Sterne et al. 2016; version 2 keeps the
# same seven bias domains). Short labels match the master sheet text after
# the leading number is removed.
robins_domain_order <- c(
  "Confounding",
  "Classification of interventions",
  "Selection of participants",
  "Deviations from intended interventions",
  "Missing data",
  "Measurement of outcomes",
  "Selection of the reported result"
)

# Revised judgments, with the reason and source for each change
robins_reaudit <- tibble::tribble(
  ~Domain,                                  ~Revised,   ~Reason,
  "Deviations from intended interventions", "Moderate",
    paste("Not rated in the original assessment. Both arms had the same weekly",
          "consultant visits and monthly dietitian review, but diets were",
          "self-selected, compliance was 'variable' (weight loss 1.1 to 16.4 kg),",
          "no adherence data are given by arm, and non-adherent women were",
          "excluded. Source: Yamashita 1998, Methods and Results, 'General Compliance'."),
  "Missing data",                           "Moderate",
    paste("Original Low ('36 allocated and 36 completed'). The paper recruited 43",
          "women; 36 completed. Seven (16%) were excluded: one for a lengthy",
          "infection and six for not keeping appointments or food diaries. The arm",
          "of the excluded women is not reported, and exclusion for non-adherence",
          "could relate to weight change. Source: Yamashita 1998, 'Subjects' and",
          "'General Compliance'.")
)

## 5a. Read the master ROBINS-I sheet ####
# Returns one row per domain (Domain, Rating, Basis) plus the overall rating as
# attribute "overall". The sheet has a title, a note, then a header row
# ('ROBINS-I domain', 'Rating', 'Basis for rating').
read_robins_master <- function(db_path, sheet = "ROBINS-I Yamashita 1998") {
  raw <- readxl::read_excel(db_path, sheet = sheet, col_names = FALSE,
                            .name_repair = "minimal")
  raw <- as.data.frame(raw)[, 1:3]
  names(raw) <- c("Domain", "Rating", "Basis")
  hdr <- which(trimws(raw$Domain) == "ROBINS-I domain")
  if (length(hdr) != 1) stop("Header row 'ROBINS-I domain' not found in sheet ", sheet)
  body <- raw[(hdr + 1):nrow(raw), ]
  # %in% (not ==) so blank rows (NA) are never matched
  overall <- trimws(body$Rating[toupper(trimws(body$Domain)) %in% "OVERALL"])
  if (length(overall) != 1) stop("Expected one OVERALL row in sheet ", sheet)
  # domain rows start with a number, e.g. "4. Missing data"
  dom <- body[grepl("^\\s*\\d+\\.", body$Domain), ]
  dom$Domain <- trimws(sub("^\\s*\\d+\\.\\s*", "", dom$Domain))
  dom$Rating <- trimws(dom$Rating)
  unknown <- setdiff(dom$Domain, robins_domain_order)
  if (length(unknown)) stop("Unrecognized ROBINS-I domain(s) in the master: ",
                            paste(unknown, collapse = ", "))
  out <- tibble::as_tibble(dom)
  attr(out, "overall") <- overall
  out
}

## 5b. Apply the re-audit and order the domains ####
# Returns a one-row wide tibble (Study, D1 to D7, Overall) for the traffic
# light, with the change log as attribute "robins_reaudit_log". The overall
# rating is the worst of the master overall and every domain, so the re-audit
# can raise it but never lower it.
apply_robins_reaudit <- function(master, study = "Yamashita 1998") {
  merged <- tibble::tibble(Domain = robins_domain_order) %>%
    dplyr::left_join(dplyr::select(master, Domain, Original = Rating), by = "Domain") %>%
    dplyr::left_join(dplyr::select(robins_reaudit, Domain, Revised), by = "Domain") %>%
    dplyr::mutate(Final = dplyr::coalesce(Revised, Original))
  if (any(is.na(merged$Final))) {
    stop("ROBINS-I domain(s) with no rating after the re-audit: ",
         paste(merged$Domain[is.na(merged$Final)], collapse = ", "))
  }
  ranked <- c(attr(master, "overall"), merged$Final)
  ranked <- ranked[ranked %in% robins_judgment_levels]
  overall <- robins_judgment_levels[max(match(ranked, robins_judgment_levels))]

  log <- merged %>%
    dplyr::filter(!purrr::map2_lgl(Original, Final, identical)) %>%
    dplyr::select(Domain, Original, Revised = Final)
  message("ROBINS-I re-audit applied for ", study, " (", nrow(log),
          " domain ratings changed; overall ", attr(master, "overall"),
          " -> ", overall, "):")
  print(as.data.frame(log), row.names = FALSE)

  wide <- tibble::tibble(Study = study)
  for (i in seq_along(robins_domain_order)) wide[[paste0("D", i)]] <- merged$Final[i]
  wide$Overall <- overall
  attr(wide, "robins_reaudit_log") <- log
  wide
}

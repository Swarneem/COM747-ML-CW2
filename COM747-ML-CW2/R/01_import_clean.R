# =====================================================================
# COM747 Coursework 2 - Stage 1: Import, clean, handle missing values, encode
# Project : Which crimes lead to police action? (England, data.police.uk)
# Author  : [Your name, B-number]  (Member A - data preparation)
# Updated : [date]
#
# Input   : data/raw/<YYYY-MM>/<YYYY-MM>-<force>-street.csv
#           Street-level crime data, data.police.uk, Open Government Licence v3.0
# Outputs : data/processed/crimes_clean.rds       every clean crime + ASB row
#           data/processed/monthly_counts.csv     month x force x crime type counts
#           data/processed/model_data_factors.rds model rows, categorical as factors
#           data/processed/model_data_onehot.rds  same rows, one-hot encoded
#           data/processed/logs/*                 cleaning log, missing-value
#                                                 reports, outcome mapping, session
#
# Run from the project root:  source("R/01_import_clean.R")
# All settings live in section 0. Nothing below it should need editing.
# =====================================================================

# ---- Project directory -----------------------------------------------
# Your Windows project folder. Keep this folder structure:
# 2026-09/
#   R/01_import_clean.R
#   data/raw/
#   data/processed/
#   figures/
# The original police CSV files must be inside data/raw (in month folders).

PROJECT_DIR <- "C:/Users/Admin/Downloads/2026-09"
setwd(PROJECT_DIR)

# Confirm that the expected raw-data folder exists before continuing.
if (!dir.exists("data/raw")) {
  stop("Could not find data/raw. Create it inside ", PROJECT_DIR,
       " and place the original police CSV files there.")
}

# ---- 0. Settings (edit here only) ------------------------------------

RAW_DIR       <- "data/raw"
PROCESSED_DIR <- "data/processed"
LOG_DIR       <- file.path(PROCESSED_DIR, "logs")
SEED          <- 747                    # shared by every stage of the project

# Which data to use. NULL means "everything found in RAW_DIR".
MONTHS_TO_USE <- NULL                   # e.g. c("2025-09", "2025-10")
FORCES_TO_USE <- NULL                   # e.g. c("metropolitan", "west-midlands")

# England only: drop non-English forces by file name ...
NON_ENGLISH_FORCES <- c("northern-ireland", "dyfed-powys", "gwent",
                        "north-wales", "south-wales", "btp")
# ... and then by neighbourhood code (English LSOAs start with E01)
ENGLISH_LSOA_PREFIX <- "E01"

# Approximate bounding box for England, to catch impossible coordinates
ENGLAND_BOX <- list(lon = c(-6.5, 1.8), lat = c(49.8, 55.9))

# Columns read from each file. Location text, LSOA name, "Reported by" and
# "Context" are never imported (data minimisation, UK GDPR Art. 5(1)(c)).
RAW_COLUMNS <- c("Crime ID", "Month", "Falls within", "Longitude",
                 "Latitude", "LSOA code", "Crime type",
                 "Last outcome category")

# Outcomes from the last N months are excluded from the target, because
# many of those crimes are still being investigated (right-censoring).
OUTCOME_LAG_MONTHS <- 3

# Rows kept for modelling (stratified by target). NULL = keep all rows.
MODEL_SAMPLE_N <- 250000

# How each police outcome label maps to the modelling target.
#   action_taken : a suspect was identified and formal or informal
#                  justice action followed (charge, caution, court, etc.)
#   no_action    : the case closed without action against a suspect
#   unresolved   : the outcome is not final, so it is excluded
# Any label not listed here stops the script, so a new label can't be
# silently mislabelled. Agree this mapping as a group.
OUTCOME_MAP <- data.frame(
  last_outcome = c(
    # action_taken (19)
    "Awaiting court outcome", "Court result unavailable",
    "Offender given a caution", "Local resolution",
    "Offender given penalty notice",
    "Offender given a drugs possession warning",
    "Suspect charged as part of another case", "Offender sent to prison",
    "Offender given suspended prison sentence", "Offender fined",
    "Offender given community sentence",
    "Offender given conditional discharge",
    "Offender given absolute discharge",
    "Offender ordered to pay compensation",
    "Offender deprived of property", "Offender otherwise dealt with",
    "Defendant found not guilty", "Defendant sent to Crown Court",
    "Court case unable to proceed",
    # no_action (6)
    "Investigation complete; no suspect identified",
    "Unable to prosecute suspect",
    "Formal action is not in the public interest",
    "Further investigation is not in the public interest",
    "Further action is not in the public interest",
    "Action to be taken by another organisation",
    # unresolved (2)
    "Under investigation", "Status update unavailable"),
  outcome_group = c(rep("action_taken", 19), rep("no_action", 6),
                    rep("unresolved", 2)),
  stringsAsFactors = FALSE)

# Columns used as model inputs
FACTOR_FEATURES  <- c("crime_type", "force", "season")
NUMERIC_FEATURES <- c("longitude", "latitude", "month_num")
TARGET           <- "action_taken"


# ---- 1. Packages -----------------------------------------------------
# install.packages(c("data.table", "dplyr"))   # run once
library(data.table)   # fast CSV reading for millions of rows
library(dplyr)        # readable data manipulation


# ---- 2. Functions ----------------------------------------------------

# 2a. Cleaning log: every step that removes rows is recorded, so the
#     paper can report exactly what was removed and why.
cleaning_log <- new.env()
cleaning_log$rows <- list()

record_step <- function(step, rows_before, rows_after, reason) {
  cleaning_log$rows[[length(cleaning_log$rows) + 1]] <- data.frame(
    step = step, rows_before = rows_before, rows_after = rows_after,
    rows_removed = rows_before - rows_after,
    pct_removed = round(100 * (rows_before - rows_after) / rows_before, 2),
    reason = reason, stringsAsFactors = FALSE)
  message(sprintf("%-34s %12s -> %12s rows", step,
                  format(rows_before, big.mark = ","),
                  format(rows_after, big.mark = ",")))
}

# Keep the rows where `keep` is TRUE and record the step.
# NA in `keep` counts as FALSE.
filter_and_log <- function(df, keep, step, reason) {
  keep[is.na(keep)] <- FALSE
  out <- df[keep, , drop = FALSE]
  record_step(step, nrow(df), nrow(out), reason)
  out
}

# 2b. "Last outcome category" -> "last_outcome_category"
standardise_names <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

# 2c. Find the street files to use, filtered by force and month
list_street_files <- function(raw_dir, excluded_forces,
                              months = NULL, forces = NULL) {
  paths <- list.files(raw_dir, pattern = "-street\\.csv$",
                      recursive = TRUE, full.names = TRUE)
  if (length(paths) == 0) stop("No *-street.csv files found in ", raw_dir)

  index <- data.frame(
    path  = paths,
    month = substr(basename(paths), 1, 7),
    force = sub("^\\d{4}-\\d{2}-(.*)-street\\.csv$", "\\1", basename(paths)),
    stringsAsFactors = FALSE)

  index <- index[!index$force %in% excluded_forces, ]
  if (!is.null(months)) index <- index[index$month %in% months, ]
  if (!is.null(forces)) index <- index[index$force %in% forces, ]
  if (nrow(index) == 0) stop("No files left after filtering - check settings")
  index
}

# 2d. Read one file: selected columns only, everything as text first
#     (types are set deliberately later, not guessed per file)
read_street_file <- function(path, columns) {
  d <- fread(path, select = columns, colClasses = "character",
             na.strings = c("", "NA"), showProgress = FALSE)
  missing_cols <- setdiff(columns, names(d))
  if (length(missing_cols) > 0) {
    stop("File ", basename(path), " is missing column(s): ",
         paste(missing_cols, collapse = ", "))
  }
  setnames(d, standardise_names(names(d)))
  d
}

# 2e. Read and stack all files
import_street_files <- function(file_index, columns) {
  message("Reading ", nrow(file_index), " files from ",
          length(unique(file_index$month)), " months and ",
          length(unique(file_index$force)), " forces ...")
  pieces <- lapply(file_index$path, read_street_file, columns = columns)
  as.data.frame(rbindlist(pieces, use.names = TRUE))
}

# 2f. Set column types explicitly and check they parsed
convert_types <- function(df) {
  df$month     <- as.Date(paste0(df$month, "-01"))
  df$longitude <- suppressWarnings(as.numeric(df$longitude))
  df$latitude  <- suppressWarnings(as.numeric(df$latitude))
  names(df)[names(df) == "falls_within"] <- "force"
  stopifnot("Some Month values could not be parsed" = !anyNA(df$month))
  df
}

# 2g. Missing values per column (saved before and after cleaning)
missing_report <- function(df) {
  data.frame(column      = names(df),
             n_missing   = colSums(is.na(df)),
             pct_missing = round(100 * colMeans(is.na(df)), 2),
             row.names   = NULL)
}

# 2h. Remove exact duplicates, then repeated crime IDs (keep the latest
#     month). ASB rows have no crime ID, so they are never treated as
#     duplicates of each other.
remove_duplicates <- function(df) {
  n_before <- nrow(df)
  df <- distinct(df)
  record_step("Exact duplicate rows", n_before, nrow(df),
              "Identical rows appearing more than once")

  df <- df[order(df$month, decreasing = TRUE), ]
  repeated_id <- !is.na(df$crime_id) & duplicated(df$crime_id)
  filter_and_log(df, !repeated_id, "Repeated crime IDs",
                 "Same crime listed twice; latest record kept")
}

# 2i. Map outcome labels to groups. Unknown labels stop the script.
map_outcomes <- function(df, outcome_map) {
  observed <- unique(na.omit(df$last_outcome_category))
  unmapped <- setdiff(observed, outcome_map$last_outcome)
  if (length(unmapped) > 0) {
    stop("Outcome labels not in OUTCOME_MAP (add them in Settings):\n  ",
         paste(unmapped, collapse = "\n  "))
  }
  df$outcome_group <- outcome_map$outcome_group[
    match(df$last_outcome_category, outcome_map$last_outcome)]

  is_asb <- df$crime_type == "Anti-social behaviour"
  df$outcome_group[is_asb] <- "not_applicable"     # ASB has no outcomes
  df$outcome_group[!is_asb & is.na(df$outcome_group)] <- "unresolved"
  df
}

# 2j. Binary target: 1 = action taken, 0 = no action, NA = excluded
#     (unresolved, anti-social behaviour, or too recent to be final)
add_target <- function(df, lag_months) {
  latest <- max(df$month)
  cutoff <- if (lag_months > 0) {
    seq(latest, by = paste0("-", lag_months, " months"), length.out = 2)[2]
  } else latest
  df$outcome_mature <- df$month <= cutoff
  df$action_taken <- ifelse(df$outcome_group == "action_taken", 1L,
                     ifelse(df$outcome_group == "no_action", 0L, NA_integer_))
  df$action_taken[!df$outcome_mature] <- NA_integer_
  df
}

# 2k. Time fields used by EDA, time series and models
add_time_fields <- function(df) {
  df$year      <- as.integer(format(df$month, "%Y"))
  df$month_num <- as.integer(format(df$month, "%m"))
  season_of_month <- c("Winter", "Winter", "Spring", "Spring", "Spring",
                       "Summer", "Summer", "Summer", "Autumn", "Autumn",
                       "Autumn", "Winter")
  df$season <- factor(season_of_month[df$month_num],
                      levels = c("Winter", "Spring", "Summer", "Autumn"))
  month_index <- df$year * 12 + df$month_num
  df$months_since_start <- month_index - min(month_index)
  df
}

# 2l. Stratified sample: keeps the same class balance as the full data
sample_stratified <- function(df, target, n, seed) {
  if (is.null(n) || n >= nrow(df)) return(df)
  set.seed(seed)
  share <- n / nrow(df)
  rows_by_class <- split(seq_len(nrow(df)), df[[target]])
  picked <- unlist(lapply(rows_by_class, function(rows)
    rows[sample.int(length(rows), round(length(rows) * share))]))
  df[sort(picked), , drop = FALSE]
}

# 2m. Model table with categorical columns as factors (for trees, glm)
build_model_factors <- function(df, target, factor_cols, numeric_cols,
                                sample_n, seed) {
  model_df <- df[!is.na(df[[target]]),
                 c(target, factor_cols, numeric_cols, "lsoa_code")]
  model_df <- sample_stratified(model_df, target, sample_n, seed)
  for (col in factor_cols) model_df[[col]] <- factor(model_df[[col]])
  droplevels(model_df)
}

# 2n. One-hot encoding (for k-NN, SVM, neural nets, scaled models).
#     Treatment coding: the first level of each factor is the reference,
#     which avoids perfect collinearity in logistic regression.
build_model_onehot <- function(model_df, target, factor_cols, numeric_cols) {
  formula_x <- as.formula(paste("~", paste(c(factor_cols, numeric_cols),
                                           collapse = " + ")))
  x <- model.matrix(formula_x, data = model_df)[, -1, drop = FALSE]
  colnames(x) <- standardise_names(colnames(x))
  out <- data.frame(model_df[[target]], x, check.names = FALSE)
  names(out)[1] <- target
  out
}

# 2o. Record the data source and licence next to the raw data
write_licence_note <- function(raw_dir) {
  note <- file.path(raw_dir, "LICENCE_NOTE.txt")
  if (!file.exists(note)) {
    writeLines(c(
      "Source : data.police.uk street-level crime data (archive download)",
      "Downloaded: [date]",
      "Licence: Open Government Licence v3.0",
      "Note   : Locations are approximate (anonymised by police.uk).",
      "         Crime and ASB data are management information and differ",
      "         from official police recorded crime statistics."), note)
  }
}


# ---- 3. Run the pipeline ---------------------------------------------

stopifnot("Run from the project root: data/raw not found" =
            dir.exists(RAW_DIR))
dir.create(LOG_DIR, recursive = TRUE, showWarnings = FALSE)
write_licence_note(RAW_DIR)

# 3a. Import
file_index <- list_street_files(RAW_DIR, NON_ENGLISH_FORCES,
                                MONTHS_TO_USE, FORCES_TO_USE)
crimes <- import_street_files(file_index, RAW_COLUMNS)
record_step("Imported (English force files)", nrow(crimes), nrow(crimes),
            "Rows read from street-level files")
write.csv(missing_report(crimes),
          file.path(LOG_DIR, "missing_before_cleaning.csv"), row.names = FALSE)

# 3b. Types
crimes <- convert_types(crimes)

# 3c. Location: needed for mapping, deprivation links and the models
crimes <- filter_and_log(
  crimes, !is.na(crimes$lsoa_code) & !is.na(crimes$longitude) &
    !is.na(crimes$latitude),
  "No location recorded", "Missing LSOA code or coordinates")
crimes <- filter_and_log(
  crimes, startsWith(crimes$lsoa_code, ENGLISH_LSOA_PREFIX),
  "Outside England (LSOA)", "LSOA code not English (e.g. Welsh W01)")
crimes <- filter_and_log(
  crimes,
  between(crimes$longitude, ENGLAND_BOX$lon[1], ENGLAND_BOX$lon[2]) &
    between(crimes$latitude, ENGLAND_BOX$lat[1], ENGLAND_BOX$lat[2]),
  "Impossible coordinates", "Outside England bounding box")

# 3d. Crime type and IDs
crimes <- filter_and_log(crimes, !is.na(crimes$crime_type),
                         "Missing crime type", "Crime type blank")
crimes <- filter_and_log(
  crimes, !is.na(crimes$crime_id) | crimes$crime_type == "Anti-social behaviour",
  "Crime without an ID", "Non-ASB row with no crime ID can't be tracked")

# 3e. Duplicates
crimes <- remove_duplicates(crimes)

# 3f. Outcomes, target and time fields
crimes <- map_outcomes(crimes, OUTCOME_MAP)
crimes <- add_target(crimes, OUTCOME_LAG_MONTHS)
crimes <- add_time_fields(crimes)
crimes$crime_id <- NULL     # identifier: no predictive value, linkage risk

write.csv(missing_report(crimes),
          file.path(LOG_DIR, "missing_after_cleaning.csv"), row.names = FALSE)

# 3g. Outputs for the other stages
monthly_counts <- crimes %>%
  count(month, force, crime_type, name = "n_crimes") %>%
  arrange(month, force, crime_type)

model_factors <- build_model_factors(crimes, TARGET, FACTOR_FEATURES,
                                     NUMERIC_FEATURES, MODEL_SAMPLE_N, SEED)
model_onehot  <- build_model_onehot(model_factors, TARGET,
                                    FACTOR_FEATURES, NUMERIC_FEATURES)

outcome_counts <- crimes %>%
  count(last_outcome_category, outcome_group, name = "n") %>%
  arrange(desc(n))

# 3h. Final checks before anything is saved
stopifnot(
  "Target must be 0 or 1" = all(model_factors[[TARGET]] %in% c(0L, 1L)),
  "Both target classes must be present" =
    length(unique(model_factors[[TARGET]])) == 2,
  "Model features must have no missing values" =
    !anyNA(model_factors[, c(FACTOR_FEATURES, NUMERIC_FEATURES)]),
  "One-hot table must have no missing values" = !anyNA(model_onehot),
  "Factor and one-hot tables must have the same rows" =
    nrow(model_factors) == nrow(model_onehot))

# 3i. Save
saveRDS(crimes,        file.path(PROCESSED_DIR, "crimes_clean.rds"))
saveRDS(model_factors, file.path(PROCESSED_DIR, "model_data_factors.rds"))
saveRDS(model_onehot,  file.path(PROCESSED_DIR, "model_data_onehot.rds"))
write.csv(monthly_counts, file.path(PROCESSED_DIR, "monthly_counts.csv"),
          row.names = FALSE)
write.csv(do.call(rbind, cleaning_log$rows),
          file.path(LOG_DIR, "cleaning_log.csv"), row.names = FALSE)
write.csv(outcome_counts, file.path(LOG_DIR, "outcome_mapping_counts.csv"),
          row.names = FALSE)
writeLines(capture.output(sessionInfo()),
           file.path(LOG_DIR, "session_info.txt"))

# 3j. Summary for the paper
cat("\n==== Stage 1 summary ====\n")
cat("Months:", format(min(crimes$month), "%Y-%m"), "to",
    format(max(crimes$month), "%Y-%m"), "\n")
cat("Clean rows (crimes + ASB):", format(nrow(crimes), big.mark = ","), "\n")
cat("Rows with a usable target:",
    format(sum(!is.na(crimes[[TARGET]])), big.mark = ","), "\n")
cat("Model rows (after sampling):",
    format(nrow(model_factors), big.mark = ","), "\n")
cat("Class balance (share of crimes with action taken):\n")
print(round(prop.table(table(model_factors[[TARGET]])), 3))
cat("One-hot columns:", ncol(model_onehot) - 1, "\n")

#model_factors <- readRDS(
  "data/processed/model_data_factors.rds"
#)

#View(model_factors)


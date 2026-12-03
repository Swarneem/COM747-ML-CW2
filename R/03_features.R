# Stage 3: build the features and split the data by time.
#
# Takes the cleaned crimes from stage 1, keeps the ones with a known
# outcome and turns them into the table the models learn from. The newest
# months are held back for testing, the months before them for validation
# and everything earlier for training, so a model is always judged on
# crimes recorded after the ones it learnt from.
#
# The features describe the crime (type, force, place, time of year) and
# the place's history: how busy it has been, and how often earlier crimes
# there led to police action.
#
# It writes that table to data/processed/model_features.rds, with a
# summary of the split and of each feature in data/processed/logs/.
#
# Run it from the project root with source("R/03_features.R").
# Everything you might want to change is in section 0.

# ---- 0. Settings (edit here only) ------------------------------------

CLEAN_PATH    <- "data/processed/crimes_clean.rds"
PROCESSED_DIR <- "data/processed"
LOG_DIR       <- file.path(PROCESSED_DIR, "logs")
SEED          <- 747                    # shared by every stage of the project

# Time-based split. The newest months are held back for testing, so the
# models are always judged on crimes recorded after the ones they learnt
# from. Twelve test months cover every season once.
TEST_MONTHS  <- 12
VALID_MONTHS <- 6                       # the months just before the test set
                                        # everything earlier is training data

# Rows kept per split (stratified by target, like stage 1).
SAMPLE_N <- c(train = 150000, valid = 50000, test = 50000)

TARGET <- "action_taken"

# Past outcomes at a place. For each crime, the models are told how many
# earlier crimes at the same place have a known outcome and what share of
# them led to action. "Same place" is counted four ways. An outcome only
# counts once it is HISTORY_LAG_MONTHS old, the same wait stage 1 applies
# before it trusts an outcome, so a crime's own outcome and the outcomes
# of recent crimes are never used.
HISTORY_LAG_MONTHS <- 3
HISTORY_GROUPS <- list(
  location      = c("longitude", "latitude"),
  location_type = c("longitude", "latitude", "crime_type"),
  lsoa          = "lsoa_code",
  lsoa_type     = c("lsoa_code", "crime_type"))

# A place with little history is pulled towards the overall action rate:
# its rate is worked out as if it had this many extra average crimes.
RATE_SMOOTHING <- 20

# Features passed to the models.
FACTOR_FEATURES  <- c("crime_type", "force", "season")
NUMERIC_FEATURES <- c("longitude", "latitude", "month_sin", "month_cos",
                      "lsoa_crimes_log", "location_crimes_log",
                      paste0(names(HISTORY_GROUPS), "_action_rate"),
                      paste0(names(HISTORY_GROUPS), "_outcomes_log"))

# Columns that describe the outcome of the crime itself. They are only
# known after the case is closed, so using any of them as a feature would
# leak the answer.
OUTCOME_COLUMNS <- c("last_outcome_category", "outcome_group", "outcome_mature")

# Kept for the split, subgroup checks and plots, but not used as features.
METADATA <- c("month", "month_num", "lsoa_code")


# ---- 1. Packages -----------------------------------------------------
# install.packages("data.table")   # run once
library(data.table)   # fast grouping and joins on 15 million rows


# ---- 2. Functions ----------------------------------------------------

# 2a. Give each month a split label: the last `test_n` eligible months are
#     "test", the `valid_n` before them "valid", the rest "train".
assign_split <- function(months, valid_n, test_n) {
  ordered <- sort(unique(months))
  stopifnot("Not enough months for a three-way split" =
              length(ordered) > valid_n + test_n)
  n <- length(ordered)
  label <- rep("train", n)
  label[(n - test_n - valid_n + 1):(n - test_n)] <- "valid"
  label[(n - test_n + 1):n] <- "test"
  factor(label[match(months, ordered)], levels = c("train", "valid", "test"))
}

# 2b. Month as a point on a circle, so December sits next to January.
#     A plain month number would treat them as eleven steps apart.
add_cyclical_month <- function(dt) {
  angle <- 2 * pi * dt$month_num / 12
  dt[, month_sin := sin(angle)]
  dt[, month_cos := cos(angle)]
  dt
}

# 2c. How busy each place was during the training months: recorded crimes
#     in the neighbourhood (LSOA) and at the exact map point. Counting only
#     the training months means the validation and test periods contribute
#     nothing, and no outcome is used, so nothing leaks into the features.
#     ASB is left out because it never has a police outcome.
add_location_history <- function(dt, history) {
  lsoa_counts <- history[, .(lsoa_crimes = .N), by = lsoa_code]
  point_counts <- history[, .(location_crimes = .N),
                          by = .(longitude, latitude)]
  dt <- merge(dt, lsoa_counts, by = "lsoa_code", all.x = TRUE, sort = FALSE)
  dt <- merge(dt, point_counts, by = c("longitude", "latitude"),
              all.x = TRUE, sort = FALSE)
  dt[is.na(lsoa_crimes), lsoa_crimes := 0L]          # place unseen in training
  dt[is.na(location_crimes), location_crimes := 0L]
  dt[, lsoa_crimes_log := log1p(lsoa_crimes)]        # counts are very skewed
  dt[, location_crimes_log := log1p(location_crimes)]
  dt
}

# 2d. Months counted from year 0, so that subtracting 3 always means
#     "three months earlier", even across a new year.
to_month_index <- function(date) {
  year(date) * 12L + data.table::month(date)
}

# 2e. Past outcomes for one way of grouping crimes (`keys`). For every row
#     it adds the number of earlier crimes in the row's group that have a
#     known outcome (logged) and the share of them that led to action.
#     "Earlier" means at least HISTORY_LAG_MONTHS before the row's month.
add_past_outcomes <- function(dt, outcomes, keys, name, overall_rate) {
  # Running totals for each group, month by month
  totals <- outcomes[, .(n = .N, actions = sum(get(TARGET))),
                     by = c(keys, "month_index")]
  setorderv(totals, c(keys, "month_index"))
  totals[, `:=`(n = cumsum(n), actions = cumsum(actions)), by = keys]

  # For each row, the totals as they stood HISTORY_LAG_MONTHS earlier
  wanted <- dt[, ..keys]
  wanted[, month_index := dt$month_index - HISTORY_LAG_MONTHS]
  past <- totals[wanted, on = c(keys, "month_index"), roll = TRUE]
  n <- fcoalesce(past$n, 0L)                 # no earlier crimes: no history
  actions <- fcoalesce(past$actions, 0L)

  dt[, paste0(name, "_outcomes_log") := log1p(n)]
  dt[, paste0(name, "_action_rate") :=
       (actions + RATE_SMOOTHING * overall_rate) / (n + RATE_SMOOTHING)]
  dt
}

# 2f. Stratified sample: keeps the class balance of the rows it is given.
sample_stratified <- function(dt, n, seed) {
  if (n >= nrow(dt)) return(dt)
  set.seed(seed)
  share <- n / nrow(dt)
  rows_by_class <- split(seq_len(nrow(dt)), dt[[TARGET]])
  picked <- unlist(lapply(rows_by_class, function(rows)
    rows[sample.int(length(rows), round(length(rows) * share))]))
  dt[sort(picked)]
}

# 2g. One line per feature for the paper's methods section.
describe_feature <- function(dt, feature) {
  x <- dt[[feature]]
  if (is.factor(x)) {
    data.table(feature = feature, type = "categorical",
               levels = nlevels(x), min = NA_real_, mean = NA_real_,
               max = NA_real_, n_missing = sum(is.na(x)))
  } else {
    data.table(feature = feature, type = "numeric", levels = NA_integer_,
               min = min(x), mean = mean(x), max = max(x),
               n_missing = sum(is.na(x)))
  }
}


# ---- 3. Run the pipeline ---------------------------------------------

stopifnot("Run stage 1 first: crimes_clean.rds not found" =
            file.exists(CLEAN_PATH))
stopifnot(
  "An outcome column is listed as a feature (leakage)" =
    !any(OUTCOME_COLUMNS %in% c(FACTOR_FEATURES, NUMERIC_FEATURES)),
  "Past outcomes must be at least one month old (leakage)" =
    HISTORY_LAG_MONTHS >= 1)
dir.create(LOG_DIR, recursive = TRUE, showWarnings = FALSE)

# 3a. Load the cleaned data
crimes <- as.data.table(readRDS(CLEAN_PATH))
needed <- c(TARGET, "month", "month_num", "crime_type", "force", "season",
            "longitude", "latitude", "lsoa_code")
stopifnot("crimes_clean.rds is missing expected columns" =
            all(needed %in% names(crimes)))

# 3b. Rows with a usable target (stage 1 already excluded ASB, unresolved
#     cases and the most recent months)
eligible <- crimes[!is.na(get(TARGET)), ..needed]
eligible[, split := assign_split(month, VALID_MONTHS, TEST_MONTHS)]
eligible[, month_index := to_month_index(month)]
train_end <- eligible[split == "train", max(month)]

# 3c. Time of year and how busy each place is
eligible <- add_cyclical_month(eligible)
history <- crimes[month <= train_end & crime_type != "Anti-social behaviour",
                  .(lsoa_code, longitude, latitude)]
eligible <- add_location_history(eligible, history)
rm(crimes, history)

# 3d. Sample each split separately, then put the rows in a fixed order so
#     a re-run gives exactly the same table
setorder(eligible, month, force, crime_type, lsoa_code, longitude, latitude)
model_features <- rbindlist(lapply(names(SAMPLE_N), function(s)
  sample_stratified(eligible[split == s], SAMPLE_N[[s]], SEED)))

# 3e. Past outcomes at each place, looked up for the sampled rows from
#     every crime with a known outcome. The overall action rate used for
#     smoothing comes from the training months only.
overall_rate <- eligible[split == "train", mean(get(TARGET))]
for (group in names(HISTORY_GROUPS)) {
  model_features <- add_past_outcomes(model_features, eligible,
                                      HISTORY_GROUPS[[group]], group,
                                      overall_rate)
}

# 3f. Categorical features as factors. Levels are fixed from the training
#     rows so every split is encoded the same way.
for (col in FACTOR_FEATURES) {
  train_levels <- sort(unique(as.character(
    model_features[split == "train"][[col]])))
  if (col == "season") {
    train_levels <- intersect(c("Winter", "Spring", "Summer", "Autumn"),
                              train_levels)
  }
  unseen <- setdiff(unique(as.character(model_features[[col]])), train_levels)
  if (length(unseen) > 0) {
    stop("Level(s) of ", col, " never seen in training: ",
         paste(unseen, collapse = ", "))
  }
  model_features[, (col) := factor(as.character(get(col)),
                                   levels = train_levels)]
}

keep <- c(TARGET, FACTOR_FEATURES, NUMERIC_FEATURES, "split", METADATA)
model_features <- model_features[, ..keep]

# 3g. Logs for the paper
split_summary <- merge(
  eligible[, .(first_month = format(min(month), "%Y-%m"),
               last_month = format(max(month), "%Y-%m"),
               months = uniqueN(month), eligible_rows = .N,
               eligible_action_pct = round(100 * mean(get(TARGET)), 2)),
           by = split],
  model_features[, .(sample_rows = .N,
                     sample_action_pct = round(100 * mean(get(TARGET)), 2)),
                 by = split],
  by = "split")[order(split)]

feature_summary <- rbindlist(lapply(
  c(FACTOR_FEATURES, NUMERIC_FEATURES), describe_feature,
  dt = model_features[split == "train"]))

# 3h. Final checks before anything is saved
stopifnot(
  "Target must be 0 or 1" = all(model_features[[TARGET]] %in% c(0L, 1L)),
  "Every split needs both target classes" =
    all(model_features[, uniqueN(get(TARGET)), by = split]$V1 == 2),
  "Features must have no missing values" =
    !anyNA(model_features[, c(FACTOR_FEATURES, NUMERIC_FEATURES),
                          with = FALSE]),
  "Past action rates must lie between 0 and 1" =
    all(unlist(model_features[, paste0(names(HISTORY_GROUPS), "_action_rate"),
                              with = FALSE]) %between% c(0, 1)),
  "Splits must not overlap in time" =
    model_features[split == "train", max(month)] <
      model_features[split == "valid", min(month)] &&
    model_features[split == "valid", max(month)] <
      model_features[split == "test", min(month)])

# 3i. Save
saveRDS(as.data.frame(model_features),
        file.path(PROCESSED_DIR, "model_features.rds"))
fwrite(split_summary, file.path(LOG_DIR, "split_summary.csv"))
fwrite(feature_summary, file.path(LOG_DIR, "feature_summary.csv"))

# 3j. Summary for the paper
cat("\n==== Stage 3 summary ====\n")
print(split_summary)
cat("\nModel features (training rows):\n")
print(feature_summary)
cat("\nSaved", format(nrow(model_features), big.mark = ","),
    "rows to data/processed/model_features.rds\n")

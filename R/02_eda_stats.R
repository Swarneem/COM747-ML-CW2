# Stage 2: explore the cleaned data and test what is linked to police action.
#
# Describes the crimes by type, police force, month and season, then tests
# whether each of those is associated with police action: chi-square tests
# with Cramer's V, followed by a logistic regression that adjusts each
# variable for the others. It also draws the figures used in the paper.
#
# It reads the outputs of stage 1 and writes its tables to results/eda/
# and figures 01 to 06 to figures/. If the full cleaned file is not
# there, it uses the smaller modelling sample from stage 1 instead.
#
# Run it from the project root with source("R/02_eda_stats.R").
# Everything you might want to change is in section 0.

# ---- 0. Settings (edit here only) ------------------------------------

PROCESSED_DIR <- "data/processed"
OUT_DIR       <- "results/eda"
FIG_DIR       <- "figures"
SEED          <- 747                    # shared by every stage of the project

TARGET <- "action_taken"

# Variables tested for an association with the outcome (chi-square)
TEST_VARIABLES <- c("crime_type", "force", "season")

# Variables for which action rates are tabulated and plotted
RATE_VARIABLES <- c("crime_type", "force", "season", "month_num")

ALPHA <- 0.05                           # significance level after Holm

SEASON_LEVELS   <- c("Winter", "Spring", "Summer", "Autumn")
SEASON_OF_MONTH <- c("Winter", "Winter", "Spring", "Spring", "Spring",
                     "Summer", "Summer", "Summer", "Autumn", "Autumn",
                     "Autumn", "Winter")

MAP_POINTS  <- 250000                   # most locations drawn on the map
ENGLAND_BOX <- list(lon = c(-6.5, 1.8), lat = c(49.8, 55.9))

MAIN_COLOUR    <- "#25678A"
NEUTRAL_COLOUR <- "#B6C1CA"


# ---- 1. Packages -----------------------------------------------------
# install.packages(c("data.table", "ggplot2", "scales", "maps"))  # run once
required_packages <- c("data.table", "ggplot2", "scales", "maps")
not_installed <- required_packages[!vapply(required_packages, requireNamespace,
                                           logical(1), quietly = TRUE)]
if (length(not_installed) > 0) {
  stop("Install packages: ", paste(not_installed, collapse = ", "))
}
library(data.table)   # fast grouping on millions of rows
library(ggplot2)      # figures


# ---- 2. Functions ----------------------------------------------------

write_table <- function(table, name) {
  fwrite(table, file.path(OUT_DIR, paste0(name, ".csv")))
}

# 2a. Recorded incidents (crimes and ASB) for each value of one column,
#     with the share of all records
count_by <- function(counts, column, total) {
  out <- counts[, .(n = sum(n_crimes)), by = column]
  out[, percent := 100 * n / total]
  out[order(-n)]
}

# 2b. Action rate for each value of one column, with a 95% Wilson
#     interval. The interval describes sampling uncertainty and assumes
#     the records are independent.
rate_table <- function(outcomes, column) {
  out <- outcomes[, .(n = .N, action = sum(action_taken)), by = column]
  out[, no_action := n - action]
  out[, rate := action / n]
  z <- qnorm(0.975)
  out[, lower := (rate + z^2 / (2 * n) -
                    z * sqrt(rate * (1 - rate) / n + z^2 / (4 * n^2))) /
        (1 + z^2 / n)]
  out[, upper := (rate + z^2 / (2 * n) +
                    z * sqrt(rate * (1 - rate) / n + z^2 / (4 * n^2))) /
        (1 + z^2 / n)]
  out[order(-rate)]
}

# 2c. Pearson chi-square test of independence between one variable and
#     the outcome, with Cramer's V as the effect size. The standardised
#     residuals show which categories drive the result and are saved.
chi_square_test <- function(outcomes, variable) {
  counts <- table(outcomes[[variable]], outcomes$outcome)
  fit <- chisq.test(counts, correct = FALSE)
  write_table(as.data.table(as.table(fit$stdres)),
              paste0("standardised_residuals_", variable))
  smaller_dimension <- min(nrow(counts) - 1, ncol(counts) - 1)
  data.table(variable = variable, n = sum(counts),
             chi_square = unname(fit$statistic), df = unname(fit$parameter),
             p = fit$p.value,
             cramers_v = sqrt(unname(fit$statistic) /
                                (sum(counts) * smaller_dimension)),
             min_expected = min(fit$expected),
             percent_expected_under_5 = 100 * mean(fit$expected < 5))
}

# 2d. Logistic regression of the outcome on crime type, force and season
#     together, so each association is adjusted for the other two. This
#     is inference about associations, not a predictive model. It is
#     fitted on counts per crime type x force x season cell, which gives
#     the same estimates as a row-level model but fits in memory.
adjusted_associations <- function(outcomes) {
  cells <- outcomes[, .(action = sum(action_taken),
                        no_action = sum(1 - action_taken)),
                    by = .(crime_type, force, season)]
  fit <- glm(cbind(action, no_action) ~ crime_type + force + season,
             data = cells, family = binomial())
  out <- as.data.table(summary(fit)$coefficients, keep.rownames = "term")
  setnames(out, c("term", "estimate", "se", "z", "p"))
  out[, `:=`(odds_ratio = exp(estimate),
             lower = exp(estimate - 1.96 * se),
             upper = exp(estimate + 1.96 * se))]
  out
}

# 2e. Shared look for every figure
figure_theme <- theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot", plot.caption = element_text(hjust = 0),
        panel.grid.minor = element_blank())

save_figure <- function(plot, name, width = 10, height = 6) {
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), plot, width = width,
         height = height, dpi = 300, bg = "white")
}

# 2f. Share of records with and without police action for each value of
#     one column, as a 100% stacked bar chart
action_share_plot <- function(outcomes, column, caption) {
  rates <- rate_table(outcomes, column)
  rates[, category := as.character(get(column))]
  if (column == "season") {
    rates[, category := factor(category, levels = SEASON_LEVELS)]
  } else if (column == "month_num") {
    rates[, category := factor(category, levels = as.character(1:12),
                               labels = month.abb)]
  } else {
    rates[, category := reorder(category, rate)]
  }
  long <- melt(rates, id.vars = "category",
               measure.vars = c("no_action", "action"),
               variable.name = "outcome", value.name = "n")
  long[, outcome := factor(outcome, levels = c("no_action", "action"),
                           labels = c("No action", "Action taken"))]
  plot <- ggplot(long, aes(category, n, fill = outcome)) +
    geom_col(position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(values = c(NEUTRAL_COLOUR, MAIN_COLOUR)) +
    labs(title = paste("Police action by", gsub("_", " ", column)),
         x = NULL, y = "Share of eligible records", fill = NULL,
         caption = caption) +
    figure_theme
  if (column %in% c("crime_type", "force")) plot <- plot + coord_flip()
  plot
}


# ---- 3. Load the data ------------------------------------------------

set.seed(SEED)
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG_DIR, showWarnings = FALSE)

# 3a. Monthly counts: every recorded crime and ASB incident
counts_path <- file.path(PROCESSED_DIR, "monthly_counts.csv")
stopifnot("Run stage 1 first: monthly_counts.csv not found" =
            file.exists(counts_path))
monthly <- fread(counts_path)
monthly[, month := as.Date(month)]
stopifnot(
  "monthly_counts.csv is missing expected columns" =
    all(c("month", "force", "crime_type", "n_crimes") %in% names(monthly)),
  "Counts must not be negative" = all(monthly$n_crimes >= 0),
  "monthly_counts.csv must have no missing values" = !anyNA(monthly))
monthly[, season := factor(SEASON_OF_MONTH[as.integer(format(month, "%m"))],
                           levels = SEASON_LEVELS)]
total_records <- sum(monthly$n_crimes)
asb_records <- monthly[crime_type == "Anti-social behaviour", sum(n_crimes)]

# 3b. Record-level outcomes. The full cleaned population is preferred;
#     the modelling sample is the fallback and has no year or date.
full_path   <- file.path(PROCESSED_DIR, "crimes_clean.rds")
sample_path <- file.path(PROCESSED_DIR, "model_data_factors.rds")
if (file.exists(full_path)) {
  outcomes <- as.data.table(readRDS(full_path))
  scope <- "Full cleaned population, eligible mature outcomes"
  locations <- outcomes[, .(longitude, latitude)]
  outcomes <- outcomes[!is.na(action_taken)]
} else {
  stopifnot("Run stage 1 first: no cleaned data or model sample found" =
              file.exists(sample_path))
  outcomes <- as.data.table(readRDS(sample_path))
  scope <- "Stratified modelling sample, eligible mature outcomes"
  locations <- outcomes[, .(longitude, latitude)]
}
stopifnot(
  "Outcome data is missing expected columns" =
    all(c(TARGET, "crime_type", "force", "season", "month_num", "longitude",
          "latitude") %in% names(outcomes)),
  "Outcome data must have no missing values in the analysed columns" =
    !anyNA(outcomes[, .(action_taken, crime_type, force, season, month_num)]),
  "Target must be 0 or 1" = all(outcomes$action_taken %in% c(0, 1)),
  "Both target classes must be present" =
    uniqueN(outcomes$action_taken) == 2)
outcomes[, action_taken := as.integer(as.character(action_taken))]
outcomes[, outcome := factor(action_taken, levels = c(0, 1),
                             labels = c("No action", "Action taken"))]


# ---- 4. Descriptive statistics ---------------------------------------

# 4a. Recorded incidents by crime type, force, month and season
crime_type_counts <- count_by(monthly, "crime_type", total_records)
force_counts      <- count_by(monthly, "force", total_records)
monthly_totals    <- count_by(monthly, "month", total_records)[order(month)]
season_counts     <- count_by(monthly, "season", total_records)[order(season)]
write_table(crime_type_counts, "crime_type_counts")
write_table(force_counts, "force_counts")
write_table(monthly_totals, "monthly_counts")
write_table(season_counts, "season_counts")

write_table(data.table(records = total_records, asb = asb_records,
                       non_asb = total_records - asb_records,
                       months = uniqueN(monthly$month),
                       forces = uniqueN(monthly$force),
                       start = min(monthly$month), end = max(monthly$month)),
            "population_summary")

# 4b. Outcome groups for every record, before the outcome lag is applied
mapping_path <- file.path(PROCESSED_DIR, "logs/outcome_mapping_counts.csv")
if (file.exists(mapping_path)) {
  outcome_groups <- fread(mapping_path)[, .(n = sum(n)), by = outcome_group]
  outcome_groups[, percent := 100 * n / sum(n)]
  write_table(outcome_groups, "population_outcome_groups_before_lag")
  stopifnot("Outcome groups must add up to the number of records" =
              sum(outcome_groups$n) == total_records)
}

# 4c. Records with and without police action
outcome_summary <- outcomes[, .(
  n = .N, action = sum(action_taken), no_action = sum(1 - action_taken),
  action_percent = 100 * mean(action_taken),
  no_action_percent = 100 * mean(1 - action_taken))]
outcome_summary[, scope := scope]
write_table(outcome_summary, "binary_outcome_summary")

# 4d. Action rate by crime type, force, season and month
for (column in RATE_VARIABLES) {
  write_table(rate_table(outcomes, column), paste0("outcomes_by_", column))
}
if ("month" %in% names(outcomes)) {
  write_table(rate_table(outcomes, "month"), "outcomes_by_calendar_month")
}


# ---- 5. Hypothesis tests ---------------------------------------------

# 5a. H0 for each variable: the outcome is independent of it. The three
#     p-values are adjusted together with Holm's method.
hypothesis_tests <- rbindlist(lapply(TEST_VARIABLES, chi_square_test,
                                     outcomes = outcomes))
hypothesis_tests[, p_holm := p.adjust(p, "holm")]
hypothesis_tests[, decision := ifelse(p_holm < ALPHA, "Reject H0",
                                      "Do not reject H0")]
write_table(hypothesis_tests, "hypothesis_tests")

# 5b. Associations adjusted for each other
write_table(adjusted_associations(outcomes), "adjusted_logistic_associations")


# ---- 6. Figures ------------------------------------------------------

count_caption <- "Source: data.police.uk; Member A cleaned aggregate; includes ASB."

# 6a. Crime type distribution
save_figure(
  ggplot(crime_type_counts, aes(reorder(crime_type, n), n)) +
    geom_col(fill = MAIN_COLOUR) +
    coord_flip() +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "Crime and ASB distribution", x = NULL,
         y = "Recorded incidents", caption = count_caption) +
    figure_theme,
  "01_crime_type_distribution", 10, 7)

# 6b. Monthly trend
save_figure(
  ggplot(monthly_totals, aes(month, n)) +
    geom_line(colour = MAIN_COLOUR, linewidth = 1) +
    geom_point(size = 1.4) +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "Monthly recorded incidents", x = NULL,
         y = "Recorded incidents", caption = count_caption) +
    figure_theme,
  "02_monthly_trends")

# 6c. Ten forces with the most recorded incidents
save_figure(
  ggplot(head(force_counts, 10), aes(reorder(force, n), n)) +
    geom_col(fill = MAIN_COLOUR) +
    coord_flip() +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "Top ten police forces by incident count", x = NULL,
         y = "Recorded incidents", caption = count_caption) +
    figure_theme,
  "03_police_force_counts")

# 6d. Seasonal counts
save_figure(
  ggplot(season_counts, aes(season, n)) +
    geom_col(fill = MAIN_COLOUR) +
    scale_y_continuous(labels = scales::comma) +
    labs(title = "Seasonal recorded incidents", x = NULL,
         y = "Recorded incidents", caption = count_caption) +
    figure_theme,
  "04_seasonal_counts")

# 6e. Police action by crime type, force, season and month
for (column in RATE_VARIABLES) {
  save_figure(action_share_plot(outcomes, column, scope),
              paste0("05_action_by_", column), 10,
              if (column == "force") 12 else 7)
}

# 6f. Where records are concentrated. This is the density of recorded
#     locations, not risk adjusted for population, and the coordinates
#     are anonymised by police.uk.
locations <- locations[is.finite(longitude) & is.finite(latitude)]
if (nrow(locations) > MAP_POINTS) {
  locations <- locations[sample.int(.N, MAP_POINTS)]
}
uk_outline <- map_data("world", region = "UK")
save_figure(
  ggplot() +
    geom_polygon(data = uk_outline, aes(long, lat, group = group),
                 fill = "grey95", colour = "grey65", linewidth = 0.2) +
    stat_bin_2d(data = locations, aes(longitude, latitude), bins = 90) +
    scale_fill_viridis_c(trans = "log10", labels = scales::comma) +
    coord_quickmap(xlim = ENGLAND_BOX$lon, ylim = ENGLAND_BOX$lat,
                   expand = FALSE) +
    labs(title = "Geographical concentration of recorded locations",
         x = "Longitude", y = "Latitude", fill = "Records/bin",
         caption = paste(scope, "; up to 250,000 locations;",
                         "approximate coordinates.")) +
    figure_theme,
  "06_geographical_density", 8, 9)


# ---- 7. Summary for the paper ----------------------------------------

writeLines(c(scope,
             paste("Full cleaned records:", total_records),
             paste("Analysis rows:", nrow(outcomes)),
             capture.output(print(outcome_summary)),
             capture.output(print(hypothesis_tests)),
             capture.output(sessionInfo())),
           file.path(OUT_DIR, "analysis_summary.txt"))
print(outcome_summary)
print(hypothesis_tests)
message("EDA complete. See figures/ and results/eda/.")

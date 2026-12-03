# Stage 5: evaluate the models and check them for fairness.
#
# Measures how well the three models from stage 4 predict police action
# on the test months, which no model has seen. It then repeats the
# comparison with time-aware cross-validation, and checks whether the
# selected model works equally well across police forces, crime types,
# seasons, months and quiet or busy neighbourhoods.
#
# It reads the predictions and chosen settings from stage 4 and writes
# its tables to results/evaluation/ and figures 08 to 16 to figures/.
#
# Run it from the project root with source("R/05_evaluate.R").
# Everything you might want to change is in section 0.

# ---- 0. Settings (edit here only) ------------------------------------

PRED_PATH     <- "data/processed/model_predictions.rds"
FEATURES_PATH <- "data/processed/model_features.rds"
SETTINGS_PATH <- "results/models/model_settings.csv"
MODELS_SCRIPT <- "R/04_models.R"
OUT_DIR       <- "results/evaluation"
FIG_DIR       <- "figures"

# Time-aware cross-validation (rolling origin). Each fold trains on every
# month up to a cut-off and is assessed on the months straight after it,
# so a model is never assessed on crimes older than its training data.
CV_FIRST_TRAIN_MONTHS <- 9
CV_ASSESS_MONTHS      <- 3

# Subgroup checks. Small groups give unstable numbers, so ROC-AUC is only
# reported when a group has enough rows and enough crimes with action.
SUBGROUP_COLUMNS  <- c("force", "crime_type", "season", "test_month",
                       "area_band")
MIN_GROUP_ROWS    <- 200
MIN_GROUP_ACTIONS <- 20
AREA_BANDS        <- 5        # neighbourhoods split into five equal bands

CALIBRATION_BINS <- 10

# One fixed colour per model in every figure (colour-blind safe).
MODEL_COLOURS <- c("Logistic regression" = "#257DE0",
                   "Decision tree"       = "#F47230",
                   "Random forest"       = "#00B894")
SINGLE_COLOUR <- "#25678A"    # single-series plots, as in the EDA figures


# ---- 1. Packages -----------------------------------------------------
# install.packages(c("data.table", "ggplot2", "pROC"))   # run once
library(data.table)   # result tables
library(ggplot2)      # figures
library(pROC)         # confidence interval for ROC-AUC

# The model and metric functions are defined once, in the modelling
# script. Loading it with RUN_TRAINING = FALSE brings in the functions
# without training anything again.
models <- new.env()
assign("RUN_TRAINING", FALSE, envir = models)
sys.source(MODELS_SCRIPT, envir = models)

TARGET       <- models$TARGET
MODEL_NAMES  <- models$MODEL_NAMES
MODEL_LABELS <- models$MODEL_LABELS


# ---- 2. Functions ----------------------------------------------------

# 2a. "mtry=3, min.node.size=20" -> list(mtry = 3, min.node.size = 20)
parse_settings <- function(text) {
  pairs <- strsplit(strsplit(text, ", ", fixed = TRUE)[[1]], "=", fixed = TRUE)
  values <- lapply(pairs, function(p) type.convert(p[2], as.is = TRUE))
  setNames(values, vapply(pairs, `[`, character(1), 1))
}

# 2b. Every headline metric for one model on one set of rows
evaluate_scores <- function(y, score, threshold) {
  cbind(models$classification_metrics(y, score, threshold),
        roc_auc = models$roc_auc(y, score),
        pr_auc  = models$pr_auc(y, score),
        brier   = mean((score - y)^2))
}

# 2c. 95% confidence interval for ROC-AUC (DeLong method)
auc_interval <- function(y, score) {
  interval <- ci.auc(roc(y, score, levels = c(0, 1), direction = "<",
                         quiet = TRUE))
  c(lower = interval[1], upper = interval[3])
}

# 2d. What a "model" scores if it predicts no action for every crime. It
#     shows why accuracy alone is misleading for this target.
no_skill_metrics <- function(y) {
  data.table(model = "none", label = "No-skill baseline",
             threshold = NA_real_, tp = 0L, fp = 0L, tn = sum(y == 0),
             fn = sum(y == 1), accuracy = mean(y == 0),
             balanced_accuracy = 0.5, precision = NA_real_, recall = 0,
             specificity = 1, f1 = NA_real_, roc_auc = 0.5,
             pr_auc = mean(y), brier = mean((mean(y) - y)^2),
             roc_auc_lower = NA_real_, roc_auc_upper = NA_real_)
}

# 2e. Rolling-origin folds over the development months
rolling_folds <- function(months, first_train, assess) {
  ordered <- sort(unique(months))
  cut_offs <- seq(first_train, length(ordered) - assess, by = assess)
  lapply(cut_offs, function(cut) {
    list(train = ordered[seq_len(cut)],
         assess = ordered[(cut + 1):(cut + assess)])
  })
}

month_range <- function(months) {
  paste(format(min(months), "%Y-%m"), "to", format(max(months), "%Y-%m"))
}

# 2f. Refit every model on each fold's training months and score the
#     months that follow, using the settings chosen in stage 4
cross_validate <- function(development, folds, settings) {
  rbindlist(lapply(seq_along(folds), function(k) {
    fold_train  <- development[development$month %in% folds[[k]]$train, ]
    fold_assess <- development[development$month %in% folds[[k]]$assess, ]
    message(sprintf("Fold %d: train %s, assess %s", k,
                    month_range(fold_train$month),
                    month_range(fold_assess$month)))
    rbindlist(lapply(MODEL_NAMES, function(name) {
      fit <- models$fit_model(name, fold_train, settings[[name]]$params)
      score <- models$predict_score(name, fit, fold_assess)
      metrics <- evaluate_scores(fold_assess[[TARGET]], score,
                                 settings[[name]]$threshold)
      data.table(fold = k, model = name, label = MODEL_LABELS[[name]],
                 train_months = month_range(fold_train$month),
                 assess_months = month_range(fold_assess$month),
                 train_rows = nrow(fold_train),
                 assess_rows = nrow(fold_assess),
                 metrics[c("roc_auc", "pr_auc", "f1", "precision", "recall")])
    }))
  }))
}

# 2g. Metrics for each value of one grouping column
subgroup_metrics <- function(pred, column, score_column, threshold) {
  groups <- split(pred, as.character(pred[[column]]))
  rbindlist(lapply(names(groups), function(group) {
    y <- groups[[group]][[TARGET]]
    score <- groups[[group]][[score_column]]
    metrics <- models$classification_metrics(y, score, threshold)
    enough <- length(y) >= MIN_GROUP_ROWS && sum(y) >= MIN_GROUP_ACTIONS
    data.table(group_type = column, group = group, n = length(y),
               actions = sum(y), actual_rate = mean(y),
               flagged_rate = mean(score >= threshold),
               precision = metrics$precision, recall = metrics$recall,
               false_positive_rate = 1 - metrics$specificity,
               roc_auc = if (enough) models$roc_auc(y, score) else NA_real_)
  }))
}

# 2h. Largest and smallest value of a metric across the groups of one type
metric_gap <- function(subgroups, metric) {
  usable <- subgroups[n >= MIN_GROUP_ROWS & !is.na(get(metric))]
  usable[, .(metric = metric,
             lowest_group = group[which.min(get(metric))],
             lowest = min(get(metric)),
             highest_group = group[which.max(get(metric))],
             highest = max(get(metric)),
             gap = max(get(metric)) - min(get(metric))),
         by = group_type]
}

# 2i. Points along the ROC and precision-recall curves: one for each
#     distinct score (rows with the same score are flagged together),
#     thinned to at most `n_points`. The first row is the ROC origin,
#     where nothing is flagged and precision is undefined.
curve_points <- function(y, score, n_points = 400) {
  ranked <- order(score, decreasing = TRUE)
  true_pos  <- cumsum(y[ranked] == 1)
  false_pos <- cumsum(y[ranked] == 0)
  cut_points <- which(!duplicated(score[ranked], fromLast = TRUE))
  keep <- cut_points[unique(round(seq(1, length(cut_points),
                                      length.out = n_points)))]
  rbind(
    data.table(false_positive_rate = 0, recall = 0, precision = NA_real_),
    data.table(false_positive_rate = false_pos[keep] / sum(y == 0),
               recall = true_pos[keep] / sum(y == 1),
               precision = true_pos[keep] / keep))
}

# 2j. Calibration: do crimes scored around 30% see action about 30% of
#     the time? Rows are grouped into equal-sized bins by score.
calibration_table <- function(y, score, bins) {
  bin <- cut(rank(score, ties.method = "first"),
             breaks = seq(0, length(score), length.out = bins + 1),
             labels = FALSE)
  data.table(bin = bin, y = y, score = score)[
    , .(n = .N, mean_score = mean(score), actual_rate = mean(y)),
    keyby = bin]
}

# 2k. Shared look for every figure, matching the EDA figures
figure_theme <- theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot", plot.caption = element_text(hjust = 0),
        panel.grid.minor = element_blank(), legend.position = "bottom")

save_figure <- function(plot, name, width = 10, height = 6) {
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), plot, width = width,
         height = height, dpi = 300, bg = "white")
}

percent_axis <- function(x) paste0(round(100 * x), "%")

# A table as lines of text, wide enough not to wrap, for the summary file
table_lines <- function(table) {
  old <- options(width = 200)
  on.exit(options(old))
  capture.output(print(table, row.names = FALSE, class = FALSE))
}

# 2l. Recall and false positive rate for each group of one type, as dots
subgroup_plot <- function(subgroups, type, overall, title) {
  data <- subgroups[group_type == type & n >= MIN_GROUP_ROWS]
  long <- melt(data, id.vars = "group",
               measure.vars = c("recall", "false_positive_rate"),
               variable.name = "metric")
  facet_names <- c(recall = "Recall (actions found)",
                   false_positive_rate = "False positive rate")
  long[, metric_label := factor(facet_names[as.character(metric)],
                                levels = facet_names)]
  reference <- data.table(
    metric_label = factor(facet_names, levels = facet_names),
    value = c(overall$recall, 1 - overall$specificity))
  group_order <- data[order(recall), group]
  ggplot(long, aes(value, factor(group, levels = group_order))) +
    geom_vline(data = reference, aes(xintercept = value),
               colour = "grey55", linetype = "dashed") +
    geom_point(colour = SINGLE_COLOUR, size = 2.5) +
    facet_wrap(~metric_label, scales = "free_x") +
    scale_x_continuous(labels = percent_axis) +
    labs(title = title, x = NULL, y = NULL,
         caption = paste("Test months. Dashed line: all test rows.",
                         "Groups under", MIN_GROUP_ROWS, "rows not shown.")) +
    figure_theme
}


# ---- 3. Run the evaluation -------------------------------------------

stopifnot(
  "Run stage 4 first: model_predictions.rds not found" =
    file.exists(PRED_PATH),
  "Run stage 4 first: model_settings.csv not found" =
    file.exists(SETTINGS_PATH),
  "Run stage 3 first: model_features.rds not found" =
    file.exists(FEATURES_PATH))
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

# 3a. Load predictions and the settings chosen in stage 4
predictions <- as.data.table(readRDS(PRED_PATH))
test <- predictions[split == "test"]
settings_table <- fread(SETTINGS_PATH)
settings <- lapply(setNames(MODEL_NAMES, MODEL_NAMES), function(name) {
  row <- settings_table[model == name]
  list(params = parse_settings(row$settings), threshold = row$threshold,
       accuracy_threshold = row$accuracy_threshold)
})
stopifnot("A model in MODEL_NAMES has no saved settings" =
            all(MODEL_NAMES %in% settings_table$model))

# The model taken forward is the one with the best validation ROC-AUC.
# It is chosen before the test months are looked at.
selected <- settings_table[which.max(valid_roc_auc), model]
selected_label <- MODEL_LABELS[[selected]]
selected_score <- paste0("score_", selected)
selected_threshold <- settings[[selected]]$threshold

# 3b. Test metrics for every model, plus the no-skill baseline
y_test <- test[[TARGET]]
test_metrics <- rbindlist(lapply(MODEL_NAMES, function(name) {
  score <- test[[paste0("score_", name)]]
  interval <- auc_interval(y_test, score)
  data.table(model = name, label = MODEL_LABELS[[name]],
             evaluate_scores(y_test, score, settings[[name]]$threshold),
             roc_auc_lower = interval[["lower"]],
             roc_auc_upper = interval[["upper"]])
}))
test_metrics <- rbind(test_metrics, no_skill_metrics(y_test))

# The same models with the threshold chosen for accuracy instead of F1
accuracy_metrics <- rbindlist(lapply(MODEL_NAMES, function(name) {
  data.table(model = name, label = MODEL_LABELS[[name]],
             models$classification_metrics(
               y_test, test[[paste0("score_", name)]],
               settings[[name]]$accuracy_threshold))
}))

confusion_matrices <- test_metrics[model != "none", .(
  actual = c("Action taken", "Action taken", "No action", "No action"),
  predicted = c("Action taken", "No action", "Action taken", "No action"),
  n = c(tp, fn, fp, tn)), by = .(model, label)]
confusion_matrices[, share_of_actual := n / sum(n), by = .(model, actual)]

# 3c. Time-aware cross-validation on the development months. The two
#     location-history features were counted once, over all the stage 3
#     training months, so in the early folds they include a few months
#     after the fold's cut-off. They hold crime counts only, never
#     outcomes, so no answer leaks, but it is a limitation to report.
features <- readRDS(FEATURES_PATH)
development <- features[features$split != "test", ]
folds <- rolling_folds(development$month, CV_FIRST_TRAIN_MONTHS,
                       CV_ASSESS_MONTHS)
cv_results <- cross_validate(development, folds, settings)
cv_summary <- cv_results[, .(folds = .N,
                             roc_auc_mean = mean(roc_auc),
                             roc_auc_sd = sd(roc_auc),
                             pr_auc_mean = mean(pr_auc),
                             pr_auc_sd = sd(pr_auc),
                             f1_mean = mean(f1), f1_sd = sd(f1)),
                         by = .(model, label)]

# 3d. Subgroup and fairness checks for the selected model
test[, test_month := format(month, "%Y-%m")]
band_labels <- paste0(seq_len(AREA_BANDS),
                      c(" (quietest)", rep("", AREA_BANDS - 2), " (busiest)"))
test[, area_band := cut(rank(lsoa_crimes_log, ties.method = "first"),
                        breaks = seq(0, .N, length.out = AREA_BANDS + 1),
                        labels = band_labels)]
subgroups <- rbindlist(lapply(SUBGROUP_COLUMNS, subgroup_metrics, pred = test,
                              score_column = selected_score,
                              threshold = selected_threshold))
subgroup_gaps <- rbindlist(lapply(
  c("recall", "false_positive_rate", "precision", "roc_auc"),
  metric_gap, subgroups = subgroups))[order(group_type, metric)]

# 3e. Where the selected model goes wrong, by crime type
flagged <- test[[selected_score]] >= selected_threshold
errors <- test[, .(false_positives = sum(flagged & y_test == 0),
                   false_negatives = sum(!flagged & y_test == 1)),
               by = crime_type]
errors[, share_of_false_positives := false_positives / sum(false_positives)]
errors[, share_of_false_negatives := false_negatives / sum(false_negatives)]
setorder(errors, -false_negatives)

# 3f. Does performance hold up through the test year?
monthly_performance <- rbindlist(lapply(MODEL_NAMES, function(name) {
  test[, {
    score <- get(paste0("score_", name))
    metrics <- evaluate_scores(get(TARGET), score, settings[[name]]$threshold)
    .(model = name, label = MODEL_LABELS[[name]], n = .N,
      actual_rate = mean(get(TARGET)), roc_auc = metrics$roc_auc,
      pr_auc = metrics$pr_auc, f1 = metrics$f1,
      precision = metrics$precision, recall = metrics$recall)
  }, keyby = test_month]
}))

# 3g. Calibration of every model's probabilities
calibration <- rbindlist(lapply(MODEL_NAMES, function(name) {
  cbind(model = name, label = MODEL_LABELS[[name]],
        calibration_table(y_test, test[[paste0("score_", name)]],
                          CALIBRATION_BINS))
}))

# 3h. Final checks before anything is saved
stopifnot(
  "Each confusion matrix must add up to the number of test rows" =
    all(confusion_matrices[, sum(n), by = model]$V1 == nrow(test)),
  "Each subgroup type must cover every test row" =
    all(subgroups[, sum(n), by = group_type]$V1 == nrow(test)),
  "Metrics must lie between 0 and 1" =
    all(unlist(test_metrics[, .(accuracy, recall, specificity, roc_auc,
                                pr_auc)]) %between% c(0, 1)))

# 3i. Save the tables
fwrite(test_metrics, file.path(OUT_DIR, "test_metrics.csv"))
fwrite(accuracy_metrics, file.path(OUT_DIR, "test_metrics_accuracy.csv"))
fwrite(confusion_matrices, file.path(OUT_DIR, "confusion_matrices.csv"))
fwrite(cv_results, file.path(OUT_DIR, "cv_results.csv"))
fwrite(cv_summary, file.path(OUT_DIR, "cv_summary.csv"))
fwrite(subgroups, file.path(OUT_DIR, "subgroup_metrics.csv"))
fwrite(subgroup_gaps, file.path(OUT_DIR, "subgroup_gaps.csv"))
fwrite(errors, file.path(OUT_DIR, "errors_by_crime_type.csv"))
fwrite(monthly_performance, file.path(OUT_DIR, "monthly_performance.csv"))
fwrite(calibration, file.path(OUT_DIR, "calibration.csv"))


# ---- 4. Figures ------------------------------------------------------

model_levels <- unname(MODEL_LABELS[MODEL_NAMES])
colour_scale <- scale_colour_manual(values = MODEL_COLOURS, name = NULL)
test_caption <- paste0("Test months ", month_range(test$month), ", ",
                       format(nrow(test), big.mark = ","), " crimes.")

curves <- rbindlist(lapply(MODEL_NAMES, function(name) {
  cbind(label = MODEL_LABELS[[name]],
        curve_points(y_test, test[[paste0("score_", name)]]))
}))
curves[, label := factor(label, levels = model_levels)]

# 4a. ROC curves
save_figure(
  ggplot(curves, aes(false_positive_rate, recall, colour = label)) +
    geom_abline(colour = "grey55", linetype = "dashed") +
    geom_line(linewidth = 0.8) +
    colour_scale +
    scale_x_continuous(labels = percent_axis) +
    scale_y_continuous(labels = percent_axis) +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    labs(title = "ROC curves on the test months",
         x = "False positive rate", y = "Recall (true positive rate)",
         caption = paste(test_caption, "Dashed line: no skill.")) +
    figure_theme,
  "08_roc_curves", 7.5, 7.5)

# 4b. Precision-recall curves. The first 1% of recall is left out: there
#     precision rests on a handful of crimes and jumps about.
save_figure(
  ggplot(curves[recall >= 0.01], aes(recall, precision, colour = label)) +
    geom_hline(yintercept = mean(y_test), colour = "grey55",
               linetype = "dashed") +
    geom_line(linewidth = 0.8) +
    colour_scale +
    scale_x_continuous(labels = percent_axis, limits = c(0, 1)) +
    scale_y_continuous(labels = percent_axis, limits = c(0, 1)) +
    labs(title = "Precision-recall curves on the test months",
         x = "Recall (share of actions found)",
         y = "Precision (share of flags that were right)",
         caption = paste(test_caption,
                         "Dashed line: share of crimes with action.")) +
    figure_theme,
  "09_pr_curves")

# 4c. Headline metrics side by side
comparison <- melt(test_metrics[model != "none"], id.vars = "label",
                   measure.vars = c("roc_auc", "pr_auc", "f1", "precision",
                                    "recall"),
                   variable.name = "metric")
metric_names <- c(roc_auc = "ROC-AUC", pr_auc = "PR-AUC", f1 = "F1",
                  precision = "Precision", recall = "Recall")
comparison[, metric := factor(metric_names[as.character(metric)],
                              levels = metric_names)]
comparison[, label := factor(label, levels = rev(model_levels))]
save_figure(
  ggplot(comparison, aes(value, label, fill = label)) +
    geom_col(width = 0.65, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.2f", value)), hjust = -0.15, size = 3.2) +
    facet_wrap(~metric, nrow = 1) +
    scale_fill_manual(values = MODEL_COLOURS) +
    scale_x_continuous(limits = c(0, 1.2), breaks = c(0, 0.5, 1)) +
    labs(title = "Model comparison on the test months", x = NULL, y = NULL,
         caption = paste(test_caption, "F1, precision and recall use each",
                         "model's validation-chosen threshold.")) +
    figure_theme,
  "10_model_comparison", 12, 3.6)

# 4d. Confusion matrices
confusion_plot <- copy(confusion_matrices)
confusion_plot[, label := factor(label, levels = model_levels)]
confusion_plot[, actual := factor(actual,
                                  levels = c("No action", "Action taken"))]
confusion_plot[, predicted := factor(predicted,
                                     levels = c("No action", "Action taken"))]
save_figure(
  ggplot(confusion_plot, aes(predicted, actual, fill = share_of_actual)) +
    geom_tile(colour = "white", linewidth = 1.5) +
    geom_text(aes(label = paste0(format(n, big.mark = ","), "\n",
                                 percent_axis(share_of_actual))), size = 3.4) +
    facet_wrap(~label, nrow = 1) +
    scale_fill_gradient(low = "#EAF3FD", high = "#6AABF1", limits = c(0, 1),
                        breaks = c(0, 0.5, 1), labels = percent_axis,
                        name = "Share of actual class") +
    labs(title = "Confusion matrices on the test months",
         x = "Predicted", y = "Actual", caption = test_caption) +
    figure_theme +
    theme(panel.grid = element_blank()),
  "11_confusion_matrices", 10, 4.8)

# 4e. Cross-validation folds
cv_plot <- copy(cv_results)
cv_plot[, label := factor(label, levels = model_levels)]
save_figure(
  ggplot(cv_plot, aes(assess_months, roc_auc, colour = label, group = label)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.5) +
    colour_scale +
    labs(title = "Time-aware cross-validation: ROC-AUC by fold",
         x = "Months assessed (trained on all earlier months)",
         y = "ROC-AUC",
         caption = "Development months only; the test months are not used.") +
    figure_theme,
  "12_cv_roc_auc")

# 4f. Subgroup checks for the selected model
overall <- test_metrics[model == selected]
save_figure(
  subgroup_plot(subgroups, "force", overall,
                paste0(selected_label, ": performance by police force")),
  "13_subgroup_force", 10, 9)
save_figure(
  subgroup_plot(subgroups, "crime_type", overall,
                paste0(selected_label, ": performance by crime type")),
  "14_subgroup_crime_type", 10, 5.5)

# 4g. Performance through the test year
monthly_plot <- copy(monthly_performance)
monthly_plot[, label := factor(label, levels = model_levels)]
save_figure(
  ggplot(monthly_plot, aes(test_month, roc_auc, colour = label,
                           group = label)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2) +
    colour_scale +
    labs(title = "ROC-AUC for each test month", x = NULL, y = "ROC-AUC",
         caption = test_caption) +
    figure_theme +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)),
  "15_performance_by_month")

# 4h. Calibration
calibration_plot <- copy(calibration)
calibration_plot[, label := factor(label, levels = model_levels)]
save_figure(
  ggplot(calibration_plot, aes(mean_score, actual_rate, colour = label)) +
    geom_abline(colour = "grey55", linetype = "dashed") +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2) +
    colour_scale +
    scale_x_continuous(labels = percent_axis) +
    scale_y_continuous(labels = percent_axis) +
    labs(title = "Calibration on the test months",
         x = "Average predicted probability of action",
         y = "Share that actually led to action",
         caption = paste0(test_caption, " ", CALIBRATION_BINS,
                          " equal-sized bins. Dashed line: perfect.")) +
    figure_theme,
  "16_calibration", 8, 7)


# ---- 5. Summary for the paper ----------------------------------------

summary_lines <- c(
  "==== Stage 5 summary ====",
  paste("Test months:", month_range(test$month), "|",
        format(nrow(test), big.mark = ","), "crimes |",
        sprintf("%.2f%% led to action", 100 * mean(y_test))),
  paste("Selected model (best validation ROC-AUC):", selected_label),
  "",
  "Test metrics:",
  table_lines(test_metrics[, .(
    label, threshold = round(threshold, 3), accuracy = round(accuracy, 3),
    precision = round(precision, 3), recall = round(recall, 3),
    f1 = round(f1, 3), roc_auc = round(roc_auc, 3),
    pr_auc = round(pr_auc, 3))]),
  "",
  paste0("With the threshold chosen for accuracy instead (always saying ",
         "\"no action\" scores ", sprintf("%.3f", mean(y_test == 0)), "):"),
  table_lines(accuracy_metrics[, .(
    label, threshold = round(threshold, 3), accuracy = round(accuracy, 3),
    precision = round(precision, 3), recall = round(recall, 3),
    f1 = round(f1, 3))]),
  "",
  "Time-aware cross-validation (mean and SD over folds):",
  table_lines(cv_summary[, .(
    label, folds, roc_auc_mean = round(roc_auc_mean, 3),
    roc_auc_sd = round(roc_auc_sd, 3), pr_auc_mean = round(pr_auc_mean, 3),
    f1_mean = round(f1_mean, 3))]),
  "",
  paste("Largest subgroup gaps for", selected_label, "(groups with at least",
        MIN_GROUP_ROWS, "rows):"),
  table_lines(subgroup_gaps[
    metric %in% c("recall", "false_positive_rate"), .(
      group_type, metric, lowest_group, lowest = round(lowest, 3),
      highest_group, highest = round(highest, 3), gap = round(gap, 3))]))
writeLines(summary_lines, file.path(OUT_DIR, "evaluation_summary.txt"))
cat(summary_lines, sep = "\n")

# Stage 4: train and tune the models.
#
# Three models try to predict whether a crime leads to police action:
# logistic regression, a decision tree and a random forest. Each one is
# tuned on the validation months, refitted on the training and validation
# months together, and then used once to score the test months.
#
# It reads the feature table from stage 3 and writes the fitted models to
# models/, the validation and test scores to
# data/processed/model_predictions.rds, and the tuning tables, chosen
# settings and feature importance to results/models/ and figures/.
#
# Run it from the project root with source("R/04_models.R"). Everything
# you might want to change is in section 0.

# ---- 0. Settings (edit here only) ------------------------------------

FEATURES_PATH <- "data/processed/model_features.rds"
PRED_PATH     <- "data/processed/model_predictions.rds"
MODEL_DIR     <- "models"
OUT_DIR       <- "results/models"
FIG_DIR       <- "figures"
SEED          <- 747                    # shared by every stage of the project

TARGET           <- "action_taken"
FACTOR_FEATURES  <- c("crime_type", "force", "season")
NUMERIC_FEATURES <- c("longitude", "latitude", "month_sin", "month_cos",
                      "lsoa_crimes_log", "location_crimes_log",
                      "location_action_rate", "location_type_action_rate",
                      "lsoa_action_rate", "lsoa_type_action_rate",
                      "location_outcomes_log", "location_type_outcomes_log",
                      "lsoa_outcomes_log", "lsoa_type_outcomes_log")
FEATURES         <- c(FACTOR_FEATURES, NUMERIC_FEATURES)

MODEL_NAMES  <- c("logistic", "tree", "forest")
MODEL_LABELS <- c(logistic = "Logistic regression", tree = "Decision tree",
                  forest = "Random forest")

# Settings tried for each model. Every row is fitted on the training months
# and scored on the validation months; the best validation ROC-AUC wins.
TUNING_GRIDS <- list(
  logistic = data.frame(setting = "default", stringsAsFactors = FALSE),
  tree     = expand.grid(cp = c(1e-3, 1e-4, 3e-5, 1e-5), maxdepth = c(8, 12),
                         minbucket = c(50, 200, 500)),
  forest   = expand.grid(mtry = c(3, 4, 6),
                         min.node.size = c(400, 800, 1600, 3200),
                         num.trees = 300)
)

N_THREADS <- max(1, parallel::detectCores() - 1)

# 05_evaluate.R reuses the functions below. It loads this file with
# RUN_TRAINING set to FALSE, which skips the training in section 3.
if (!exists("RUN_TRAINING")) RUN_TRAINING <- TRUE


# ---- 1. Packages -----------------------------------------------------
# install.packages(c("data.table", "rpart", "ranger", "ggplot2"))  # run once
library(data.table)   # result tables
library(rpart)        # decision tree
library(ranger)       # random forest
library(ggplot2)      # feature importance figure


# ---- 2. Functions ----------------------------------------------------

# Formula used by the models that take one. It is built here rather than
# inside fit_model() because a fitted model keeps its formula's
# environment, and inside the function that would include the training
# data, making every saved model hundreds of megabytes larger.
MODEL_FORMULA <- reformulate(FEATURES, response = ".target")

# 2a. Fit one model with the given settings
fit_model <- function(name, train, params) {
  data <- cbind(.target = train[[TARGET]], train[FEATURES])
  set.seed(SEED)

  if (name == "logistic") {
    model <- glm(MODEL_FORMULA, data = data, family = binomial(),
                 model = FALSE, y = FALSE)

  } else if (name == "tree") {
    # method = "anova" on the 0/1 target grows a probability tree: each
    # leaf predicts the share of its crimes that led to action. rpart's
    # "class" method hardly splits here, because with one crime in eight
    # leading to action a split rarely changes a leaf's majority class.
    model <- rpart(MODEL_FORMULA, data = data, method = "anova",
                   control = rpart.control(cp = params$cp,
                                           maxdepth = params$maxdepth,
                                           minbucket = params$minbucket,
                                           xval = 0))

  } else if (name == "forest") {
    model <- ranger(x = train[FEATURES],
                    y = factor(train[[TARGET]], levels = c(0, 1)),
                    num.trees = params$num.trees, mtry = params$mtry,
                    min.node.size = params$min.node.size,
                    probability = TRUE, importance = "impurity",
                    respect.unordered.factors = "order",
                    seed = SEED, num.threads = N_THREADS, verbose = FALSE)

  } else {
    stop("Unknown model: ", name)
  }
  list(model = model, params = params)
}

# 2b. Score new rows: the model's estimated probability of police action
predict_score <- function(name, fit, newdata) {
  model <- fit$model
  if (name == "logistic") {
    as.numeric(predict(model, newdata = newdata[FEATURES], type = "response"))
  } else if (name == "tree") {
    as.numeric(predict(model, newdata = newdata[FEATURES]))
  } else if (name == "forest") {
    as.numeric(predict(model, data = newdata[FEATURES],
                       num.threads = N_THREADS)$predictions[, "1"])
  } else {
    stop("Unknown model: ", name)
  }
}

# 2c. Area under the ROC curve: the chance that a randomly chosen crime
#     with action is scored above a randomly chosen crime without.
roc_auc <- function(y, score) {
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  if (n_pos == 0 || n_neg == 0) return(NA_real_)
  (sum(rank(score)[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

# 2d. Area under the precision-recall curve (average precision). More
#     informative than ROC-AUC when one class is rare, as it is here.
pr_auc <- function(y, score) {
  if (sum(y == 1) == 0) return(NA_real_)
  y_sorted <- y[order(score, decreasing = TRUE)]
  precision_at_k <- cumsum(y_sorted) / seq_along(y_sorted)
  mean(precision_at_k[y_sorted == 1])
}

# 2e. Confusion-matrix metrics at a given probability threshold
classification_metrics <- function(y, score, threshold) {
  predicted <- as.integer(score >= threshold)
  tp <- sum(predicted == 1 & y == 1)
  fp <- sum(predicted == 1 & y == 0)
  tn <- sum(predicted == 0 & y == 0)
  fn <- sum(predicted == 0 & y == 1)
  precision   <- if (tp + fp > 0) tp / (tp + fp) else NA_real_
  recall      <- if (tp + fn > 0) tp / (tp + fn) else NA_real_
  specificity <- if (tn + fp > 0) tn / (tn + fp) else NA_real_
  f1 <- if (is.na(precision) || is.na(recall) || precision + recall == 0) {
    NA_real_
  } else {
    2 * precision * recall / (precision + recall)
  }
  data.frame(threshold = threshold, tp = tp, fp = fp, tn = tn, fn = fn,
             accuracy = (tp + tn) / length(y),
             balanced_accuracy = mean(c(recall, specificity)),
             precision = precision, recall = recall,
             specificity = specificity, f1 = f1)
}

# 2f. Threshold that gives the best value of one metric ("f1" or
#     "accuracy") on the validation rows
best_threshold <- function(y, score, metric) {
  candidates <- unique(quantile(score, probs = seq(0.01, 0.999, by = 0.001),
                                names = FALSE))
  values <- vapply(candidates, function(t)
    classification_metrics(y, score, t)[[metric]], numeric(1))
  candidates[which.max(values)]
}

# 2g. Settings as readable text, e.g. "mtry=3, min.node.size=200"
describe_params <- function(params) {
  paste(names(params), unlist(params), sep = "=", collapse = ", ")
}

# 2h. Try every row of a model's grid and report validation performance
tune_model <- function(name, grid, train, valid) {
  results <- lapply(seq_len(nrow(grid)), function(i) {
    params <- as.list(grid[i, , drop = FALSE])
    started <- Sys.time()
    fit <- fit_model(name, train, params)
    score <- predict_score(name, fit, valid)
    seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    message(sprintf("  %-9s %-45s ROC-AUC %.4f  (%.0fs)", name,
                    describe_params(params),
                    roc_auc(valid[[TARGET]], score), seconds))
    list(params = params, score = score,
         row = data.frame(model = name, settings = describe_params(params),
                          valid_roc_auc = roc_auc(valid[[TARGET]], score),
                          valid_pr_auc = pr_auc(valid[[TARGET]], score),
                          seconds = round(seconds, 1),
                          stringsAsFactors = FALSE))
  })
  table <- do.call(rbind, lapply(results, `[[`, "row"))
  best <- which.max(table$valid_roc_auc)
  table$chosen <- seq_len(nrow(table)) == best
  list(table = table, params = results[[best]]$params,
       valid_score = results[[best]]$score)
}

# 2i. How much the tree and the forest leaned on each feature, as shares
#     that add up to 1. Logistic regression has coefficients instead.
feature_importance <- function(name, fit) {
  raw <- fit$model$variable.importance
  if (is.null(raw)) return(NULL)
  data.frame(model = name, feature = names(raw),
             importance = as.numeric(raw) / sum(raw), row.names = NULL)
}

# 2j. A fitted glm keeps a copy of its training data and several vectors
#     as long as it. Predictions only need the coefficients, so the rest
#     is dropped before the model is saved.
slim_glm <- function(model) {
  bulky <- c("data", "y", "residuals", "fitted.values", "effects",
             "linear.predictors", "weights", "prior.weights")
  model[bulky] <- NULL
  model$qr$qr <- NULL
  model
}


# ---- 3. Run the pipeline ---------------------------------------------

if (RUN_TRAINING) {

stopifnot("Run stage 3 first: model_features.rds not found" =
            file.exists(FEATURES_PATH))
for (dir in c(MODEL_DIR, OUT_DIR, FIG_DIR)) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
}

# 3a. Load the feature table and separate the three time periods
features <- readRDS(FEATURES_PATH)
stopifnot("Feature table is missing expected columns" =
            all(c(TARGET, FEATURES, "split", "month") %in% names(features)))
train <- features[features$split == "train", ]
valid <- features[features$split == "valid", ]
test  <- features[features$split == "test", ]

# 3b. Tune each model: fit on the training months, score the validation
#     months, keep the best setting
message("Tuning on ", format(nrow(train), big.mark = ","), " training and ",
        format(nrow(valid), big.mark = ","), " validation rows")
tuned <- lapply(setNames(MODEL_NAMES, MODEL_NAMES), function(name)
  tune_model(name, TUNING_GRIDS[[name]], train, valid))
tuning_results <- do.call(rbind, lapply(tuned, `[[`, "table"))

# 3c. Two decision thresholds for each model, both chosen on the
#     validation months. The main one gives the best F1, a balance between
#     finding the crimes with action and raising false alarms. The other
#     gives the best accuracy; because only about one crime in eight leads
#     to action, it flags far fewer crimes.
thresholds <- vapply(tuned, function(t)
  best_threshold(valid[[TARGET]], t$valid_score, "f1"), numeric(1))
accuracy_thresholds <- vapply(tuned, function(t)
  best_threshold(valid[[TARGET]], t$valid_score, "accuracy"), numeric(1))

# 3d. Final models: refit the chosen settings on training + validation
#     months together, so the models have seen the most recent data
#     available before the test period starts
development <- rbind(train, valid)
message("Refitting chosen settings on ",
        format(nrow(development), big.mark = ","), " development rows")
final <- lapply(setNames(MODEL_NAMES, MODEL_NAMES), function(name) {
  started <- Sys.time()
  fit <- fit_model(name, development, tuned[[name]]$params)
  fit$seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  message(sprintf("  %-9s refit in %.0fs", name, fit$seconds))
  fit
})

# 3e. Score the test months with the final models. Validation scores come
#     from the tuning fits, which never saw the validation months.
score_columns <- paste0("score_", MODEL_NAMES)
info_columns <- c("split", "month", "month_num", TARGET, FACTOR_FEATURES,
                  "lsoa_code", "lsoa_crimes_log")
valid_pred <- valid[info_columns]
test_pred  <- test[info_columns]
for (name in MODEL_NAMES) {
  valid_pred[[paste0("score_", name)]] <- tuned[[name]]$valid_score
  test_pred[[paste0("score_", name)]] <-
    predict_score(name, final[[name]], test)
}
predictions <- rbind(valid_pred, test_pred)

# 3f. Settings table for the paper
model_settings <- do.call(rbind, lapply(MODEL_NAMES, function(name) {
  chosen <- tuning_results[tuning_results$model == name &
                             tuning_results$chosen, ]
  data.frame(model = name, label = MODEL_LABELS[[name]],
             settings = describe_params(tuned[[name]]$params),
             threshold = thresholds[[name]],
             accuracy_threshold = accuracy_thresholds[[name]],
             valid_roc_auc = chosen$valid_roc_auc,
             valid_pr_auc = chosen$valid_pr_auc,
             final_train_rows = nrow(development),
             final_fit_seconds = round(final[[name]]$seconds, 1),
             stringsAsFactors = FALSE)
}))

# 3g. What the models relied on
importance <- do.call(rbind, lapply(MODEL_NAMES, function(name)
  feature_importance(name, final[[name]])))
coefficients <- as.data.frame(summary(final$logistic$model)$coefficients)
names(coefficients) <- c("estimate", "std_error", "z", "p")
coefficients <- cbind(term = rownames(coefficients), coefficients,
                      odds_ratio = exp(coefficients$estimate),
                      row.names = NULL)

# 3h. Final checks before anything is saved
stopifnot(
  "Every model needs a score for every validation and test row" =
    !anyNA(predictions[score_columns]),
  "Scores must be probabilities between 0 and 1" =
    all(unlist(predictions[score_columns]) >= 0 &
          unlist(predictions[score_columns]) <= 1),
  "Prediction rows must match the validation and test rows" =
    nrow(predictions) == nrow(valid) + nrow(test))

# 3i. Save
final$logistic$model <- slim_glm(final$logistic$model)
for (name in MODEL_NAMES) {
  saveRDS(list(model = final[[name]]$model, params = final[[name]]$params,
               threshold = thresholds[[name]],
               accuracy_threshold = accuracy_thresholds[[name]],
               features = FEATURES),
          file.path(MODEL_DIR, paste0(name, ".rds")))
}
saveRDS(predictions, PRED_PATH)
fwrite(tuning_results, file.path(OUT_DIR, "tuning_results.csv"))
fwrite(model_settings, file.path(OUT_DIR, "model_settings.csv"))
fwrite(importance, file.path(OUT_DIR, "feature_importance.csv"))
fwrite(coefficients, file.path(OUT_DIR, "logistic_coefficients.csv"))
writeLines(capture.output(sessionInfo()),
           file.path(OUT_DIR, "session_info.txt"))

importance$label <- MODEL_LABELS[importance$model]
importance_plot <- ggplot(importance,
                          aes(reorder(feature, importance), importance)) +
  geom_col(fill = "#25678A") +
  coord_flip() +
  facet_wrap(~label) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  labs(title = "What the tree-based models relied on",
       x = NULL, y = "Share of total importance",
       caption = paste("Final models, fitted on training + validation",
                       "months. Importance is each feature's share of the",
                       "total split improvement.")) +
  theme_minimal(base_size = 12) +
  theme(plot.title.position = "plot", plot.caption = element_text(hjust = 0),
        panel.grid.minor = element_blank())
ggsave(file.path(FIG_DIR, "07_feature_importance.png"), importance_plot,
       width = 9, height = 6, dpi = 300, bg = "white")

# 3j. Summary for the paper
cat("\n==== Stage 4 summary ====\n")
cat("Training months:  ", format(min(train$month), "%Y-%m"), "to",
    format(max(train$month), "%Y-%m"), "\n")
cat("Validation months:", format(min(valid$month), "%Y-%m"), "to",
    format(max(valid$month), "%Y-%m"), "\n")
cat("Test months:      ", format(min(test$month), "%Y-%m"), "to",
    format(max(test$month), "%Y-%m"), "\n\n")
print(model_settings[c("label", "settings", "threshold",
                       "accuracy_threshold", "valid_roc_auc",
                       "valid_pr_auc")], row.names = FALSE)
cat("\nModels saved to", MODEL_DIR, "and predictions to", PRED_PATH, "\n")

}

# Data preparation, models and scores, shared by the analysis and score.R.
#
# The rows are in date order, so "earlier" and "later" matter everywhere.
# Each "fit_" function takes training rows (oldest first), chooses its settings using only those
# rows, and returns a function giving the probability of "yes" for new rows.

suppressWarnings(suppressMessages({
  library(rpart)
  library(randomForest)
  library(xgboost)
}))

load_data <- function(path = "bank_marketing.csv") {
  d <- read.csv(path, sep = ";", stringsAsFactors = TRUE)
  d$y <- as.integer(d$y == "yes")
  d
}

# Everything known before a call is made. "duration" is left out: it is the length of the call,
# which nobody knows until the call is over.
FEATURES <- c("age", "job", "marital", "education", "default", "balance", "housing", "loan",
              "contact", "day", "month", "campaign", "pdays", "previous", "poutcome")
CALENDAR <- c("day", "month")

design <- function(d, features) model.matrix(~ . - 1, d[, features, drop = FALSE])

# the newest fifth of the training rows, held back to choose settings
later_part <- function(n) seq_len(n) > floor(0.8 * n)

tune <- function(train, grid, fit_one) {
  hold <- later_part(nrow(train))
  quality <- sapply(seq_len(nrow(grid)), function(i) {
    model <- fit_one(train[!hold, ], grid[i, , drop = FALSE])
    auc(train$y[hold], model(train[hold, ]))
  })
  grid[which.max(quality), , drop = FALSE]
}

# ---- scores ----------------------------------------------------------------------------------
# chance that a random "yes" is ranked above a random "no"
auc <- function(actual, score) {
  r <- rank(score)
  positives <- sum(actual == 1)
  (sum(r[actual == 1]) - positives * (positives + 1) / 2) / (positives * sum(actual == 0))
}

# share of all subscribers found when only the best-ranked `share` of clients are called
found_in_top <- function(actual, score, share = 0.2) {
  set.seed(1)
  order_by <- order(score, runif(length(score)), decreasing = TRUE)   # ties in random order
  sum(actual[order_by][seq_len(round(share * length(actual)))]) / sum(actual)
}

# ---- baselines -------------------------------------------------------------------------------
# call people who said yes last time first
fit_rule <- function(train) function(new) as.numeric(new$poutcome == "success")

# ---- models ----------------------------------------------------------------------------------
# fitted on a 0/1 column for every category, so that a value missing from the training rows
# (nobody had a previous campaign in the oldest data) does not stop it
fit_logistic <- function(train, features = FEATURES) {
  with_intercept <- function(d) cbind(1, model.matrix(~ ., d[, features, drop = FALSE])[, -1, drop = FALSE])
  model <- suppressWarnings(glm.fit(with_intercept(train), train$y, family = binomial()))
  weights <- ifelse(is.na(model$coefficients), 0, model$coefficients)
  function(new) as.numeric(plogis(with_intercept(new) %*% weights))
}

fit_tree_with <- function(train, settings) {
  model <- rpart(factor(y) ~ ., data = train[, c(FEATURES, "y")], method = "class",
                 control = rpart.control(cp = settings$cp, minbucket = 50, xval = 0))
  function(new) as.numeric(predict(model, new, type = "prob")[, "1"])
}
fit_tree <- function(train) fit_tree_with(train, tune(train, data.frame(cp = c(0.0005, 0.002, 0.008)), fit_tree_with))

fit_forest_with <- function(train, settings) {
  set.seed(42)
  model <- randomForest(train[, FEATURES], factor(train$y), ntree = 200, nodesize = settings$nodesize)
  function(new) as.numeric(predict(model, new[, FEATURES], type = "prob")[, "1"])
}
fit_forest <- function(train) fit_forest_with(train, tune(train, data.frame(nodesize = c(20, 100, 400)), fit_forest_with))

fit_boost_with <- function(features) function(train, settings) {
  model <- xgb.train(
    params = list(objective = "binary:logistic", max_depth = settings$max_depth,
                  learning_rate = 0.03, subsample = 0.8, nthread = 1, seed = 42),
    data = xgb.DMatrix(design(train, features), label = train$y), nrounds = settings$nrounds
  )
  function(new) as.numeric(predict(model, design(new, features)))
}
fit_boost <- function(features = FEATURES) function(train) {
  grid <- expand.grid(max_depth = c(2, 3, 5), nrounds = c(100, 300))
  set.seed(42)
  best <- tune(train, grid, fit_boost_with(features))
  set.seed(42)
  fit_boost_with(features)(train, best)
}

MODELS <- list(
  "Previous success first" = fit_rule,
  "Logistic regression" = fit_logistic,
  "Decision tree" = fit_tree,
  "Random forest" = fit_forest,
  "XGBoost" = fit_boost(),
  "XGBoost without date" = fit_boost(setdiff(FEATURES, CALENDAR))
)

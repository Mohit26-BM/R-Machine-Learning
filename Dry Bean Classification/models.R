# Data preparation and models, shared by the analysis and classify.R.
#
# Every model is fitted with fit(training rows, settings) and returns a function that gives the
# class of new rows, or with probability = TRUE the probability of each class.
# Scaling is always worked out from the training rows.

suppressWarnings(suppressMessages({
  library(MASS)
  library(nnet)
  library(class)
  library(e1071)
  library(randomForest)
  library(xgboost)
}))

load_data <- function(path = "dry_beans.csv") {
  d <- unique(read.csv(path))                      # drop rows that are exact copies
  d$Class <- factor(d$Class)
  d
}

features_of <- function(d) as.matrix(d[, setdiff(names(d), "Class"), drop = FALSE])

scaler <- function(x) {
  centre <- colMeans(x)
  spread <- apply(x, 2, sd)
  spread[spread == 0] <- 1
  function(new) scale(new[, colnames(x), drop = FALSE], center = centre, scale = spread)
}

# every fold gets the same mix of bean types
stratified_folds <- function(y, k, seed) {
  set.seed(seed)
  fold <- integer(length(y))
  for (level in levels(y)) {
    rows <- which(y == level)
    fold[rows] <- sample(rep(seq_len(k), length.out = length(rows)))
  }
  fold
}

# a function that returns classes, or probabilities as a matrix with one column per class
answering <- function(probabilities, classes) {
  function(new, probability = FALSE) {
    p <- probabilities(new)
    p <- p[, classes, drop = FALSE]
    if (probability) p else factor(classes[max.col(p, ties.method = "first")], levels = classes)
  }
}

fit_common <- function(train, settings) {
  answer <- names(which.max(table(train$Class)))
  classes <- levels(train$Class)
  answering(function(new) {
    p <- matrix(0, nrow(new), length(classes), dimnames = list(NULL, classes))
    p[, answer] <- 1
    p
  }, classes)
}

fit_lda <- function(train, settings) {
  scaled <- scaler(features_of(train))
  model <- lda(scaled(features_of(train)), train$Class)
  answering(function(new) predict(model, scaled(features_of(new)))$posterior, levels(train$Class))
}

fit_logistic <- function(train, settings) {
  scaled <- scaler(features_of(train))
  set.seed(1)
  model <- multinom(train$Class ~ scaled(features_of(train)), decay = settings$decay, maxit = 500, trace = FALSE)
  classes <- levels(train$Class)
  answering(function(new) {
    z <- cbind(1, scaled(features_of(new))) %*% t(rbind(0, coef(model)))
    z <- exp(z - apply(z, 1, max))
    p <- z / rowSums(z)
    colnames(p) <- classes
    p
  }, classes)
}

fit_knn <- function(train, settings) {
  scaled <- scaler(features_of(train))
  x <- scaled(features_of(train))
  classes <- levels(train$Class)
  answering(function(new) {
    set.seed(1)
    nearest <- knn(x, scaled(features_of(new)), train$Class, k = settings$k, prob = TRUE, use.all = FALSE)
    share <- attr(nearest, "prob")                  # only the winning class's share is returned
    p <- matrix((1 - share) / (length(classes) - 1), nrow(new), length(classes), dimnames = list(NULL, classes))
    p[cbind(seq_len(nrow(new)), match(nearest, classes))] <- share
    p
  }, classes)
}

fit_svm <- function(train, settings, with_probability = FALSE) {
  scaled <- scaler(features_of(train))
  set.seed(1)
  model <- svm(scaled(features_of(train)), train$Class, kernel = "radial", cost = settings$cost,
               gamma = settings$gamma, probability = with_probability, scale = FALSE)
  classes <- levels(train$Class)
  function(new, probability = FALSE) {
    z <- scaled(features_of(new))
    if (!probability) return(factor(as.character(predict(model, z)), levels = classes))
    stopifnot(with_probability)
    attr(predict(model, z, probability = TRUE), "probabilities")[, classes, drop = FALSE]
  }
}

fit_forest <- function(train, settings) {
  set.seed(42)
  model <- randomForest(features_of(train), train$Class, ntree = 300, mtry = settings$mtry)
  answering(function(new) predict(model, features_of(new), type = "prob"), levels(train$Class))
}

fit_boost <- function(train, settings) {
  classes <- levels(train$Class)
  model <- xgb.train(
    params = list(objective = "multi:softprob", num_class = length(classes), max_depth = settings$max_depth,
                  learning_rate = 0.1, subsample = 0.8, nthread = 1, seed = 42),
    data = xgb.DMatrix(features_of(train), label = as.integer(train$Class) - 1), nrounds = settings$nrounds
  )
  answering(function(new) {
    p <- predict(model, features_of(new))
    if (is.null(dim(p))) p <- matrix(p, ncol = length(classes), byrow = TRUE)
    colnames(p) <- classes
    p
  }, classes)
}

# each model with the settings to try
MODELS <- list(
  "Most common type (no model)" = list(fit = fit_common, grid = data.frame(none = 0)),
  "Linear discriminant (LDA)" = list(fit = fit_lda, grid = data.frame(none = 0)),
  "Logistic regression" = list(fit = fit_logistic, grid = data.frame(decay = c(0, 0.001, 0.1))),
  "K nearest neighbours" = list(fit = fit_knn, grid = data.frame(k = c(5, 9, 15, 25))),
  "Support vector machine" = list(fit = fit_svm, grid = expand.grid(cost = c(1, 10, 100), gamma = c(0.02, 0.06, 0.2))),
  "Random forest" = list(fit = fit_forest, grid = data.frame(mtry = c(3, 4, 6))),
  "XGBoost" = list(fit = fit_boost, grid = expand.grid(max_depth = c(3, 5), nrounds = c(150, 300)))
)

# ---- scores ----------------------------------------------------------------------------------
accuracy <- function(actual, predicted) mean(actual == predicted)

# F1 worked out for each bean type, then averaged, so rare types count as much as common ones
macro_f1 <- function(actual, predicted) {
  mean(sapply(levels(actual), function(level) {
    hit <- sum(predicted == level & actual == level)
    if (hit == 0) 0 else 2 * hit / (sum(predicted == level) + sum(actual == level))
  }))
}

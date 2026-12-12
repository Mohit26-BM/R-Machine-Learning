# Data preparation and model fitting, shared by the analysis and predict.R.
#
# Every "fit_" function takes training rows, chooses its own settings using only those rows,
# and returns a function that predicts strength for new rows.

suppressWarnings(suppressMessages({
  library(glmnet)
  library(randomForest)
  library(xgboost)
  library(nnet)
}))

INGREDIENTS <- c("cement", "slag", "ash", "water", "superplasticizer", "coarseagg", "fineagg")

load_data <- function(path = "concrete_data.csv") {
  d <- read.csv(path)
  names(d) <- trimws(names(d))
  unique(d)                                        # drop rows that are exact copies
}

# rows with the same ingredient amounts are the same mix, tested at different ages or repeated
mix_id <- function(d) as.integer(factor(do.call(paste, d[INGREDIENTS])))

add_features <- function(d) {
  d$binder <- d$cement + d$slag + d$ash            # everything that sets and hardens
  d$water_binder <- d$water / d$binder
  d$log_age <- log(d$age)
  d
}
FEATURES <- c(INGREDIENTS, "age", "binder", "water_binder", "log_age")
design <- function(d) as.matrix(add_features(d)[, FEATURES])

# fold numbers that keep all rows of a mix together
group_folds <- function(groups, k, seed) {
  set.seed(seed)
  ids <- unique(groups)
  fold_of_mix <- sample(rep(seq_len(k), length.out = length(ids)))
  fold_of_mix[match(groups, ids)]
}

rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))

# pick the row of `grid` with the lowest error across grouped folds of the training rows
tune <- function(train, grid, fit_one) {
  fold <- group_folds(mix_id(train), 5, seed = 1)
  error <- sapply(seq_len(nrow(grid)), function(i) {
    mean(sapply(1:5, function(k) {
      model <- fit_one(train[fold != k, ], grid[i, , drop = FALSE])
      rmse(train$strength[fold == k], model(train[fold == k, ]))
    }))
  })
  grid[which.min(error), , drop = FALSE]
}

# ---- baselines ------------------------------------------------------------------------------
fit_mean <- function(train) {
  average <- mean(train$strength)
  function(new) rep(average, nrow(new))
}

# the engineer's rule of thumb: less water per binder and more time give stronger concrete
fit_rule <- function(train) {
  model <- lm(strength ~ water_binder + log_age, data = add_features(train))
  function(new) as.numeric(predict(model, add_features(new)))
}

# ---- linear models --------------------------------------------------------------------------
fit_linear <- function(train) {
  model <- lm(strength ~ ., data = data.frame(design(train), strength = train$strength))
  function(new) suppressWarnings(as.numeric(predict(model, data.frame(design(new)))))
}

fit_glmnet <- function(alpha) function(train) {
  fold <- group_folds(mix_id(train), 5, seed = 1)
  model <- cv.glmnet(design(train), train$strength, alpha = alpha, foldid = fold)
  function(new) as.numeric(predict(model, design(new), s = "lambda.min"))
}
fit_ridge <- fit_glmnet(0)
fit_lasso <- fit_glmnet(1)

# ---- tree ensembles -------------------------------------------------------------------------
fit_forest_with <- function(train, settings) {
  set.seed(42)
  model <- randomForest(design(train), train$strength, ntree = 300, mtry = settings$mtry)
  function(new) as.numeric(predict(model, design(new)))
}
fit_forest <- function(train) {
  best <- tune(train, data.frame(mtry = c(3, 5, 7)), fit_forest_with)
  fit_forest_with(train, best)
}

fit_boost_with <- function(train, settings) {
  model <- xgb.train(
    params = list(objective = "reg:squarederror", max_depth = settings$max_depth,
                  learning_rate = 0.05, subsample = 0.8, nthread = 1, seed = 42),
    data = xgb.DMatrix(design(train), label = train$strength), nrounds = settings$nrounds
  )
  function(new) as.numeric(predict(model, design(new)))
}
BOOST_GRID <- expand.grid(max_depth = c(3, 4, 6), nrounds = c(300, 700))
fit_boost <- function(train) {
  set.seed(42)
  best <- tune(train, BOOST_GRID, fit_boost_with)
  set.seed(42)
  fit_boost_with(train, best)
}

# ---- neural network -------------------------------------------------------------------------
# one hidden layer; five networks with different starting weights are averaged
fit_network_with <- function(train, settings) {
  x <- design(train)
  centre <- colMeans(x)
  spread <- apply(x, 2, sd)
  spread[spread == 0] <- 1
  scaled <- function(m) scale(m, center = centre, scale = spread)
  y_mean <- mean(train$strength)
  y_sd <- sd(train$strength)
  networks <- lapply(1:5, function(seed) {
    set.seed(seed)
    nnet(scaled(x), (train$strength - y_mean) / y_sd, size = settings$size, decay = settings$decay,
         linout = TRUE, maxit = 600, trace = FALSE)
  })
  function(new) {
    z <- scaled(design(new))
    rowMeans(sapply(networks, function(n) as.numeric(predict(n, z)))) * y_sd + y_mean
  }
}
fit_network <- function(train) {
  best <- tune(train, expand.grid(size = c(6, 10), decay = c(0.01, 0.1)), fit_network_with)
  fit_network_with(train, best)
}

MODELS <- list(
  "Average (no model)" = fit_mean,
  "Water/binder + age rule" = fit_rule,
  "Linear regression" = fit_linear,
  "Ridge" = fit_ridge,
  "Lasso" = fit_lasso,
  "Random forest" = fit_forest,
  "XGBoost" = fit_boost,
  "Neural network" = fit_network
)

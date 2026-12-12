# H1N1 Vaccine Uptake Prediction



# Goal

Predict whether a survey respondent got the H1N1 vaccine (`h1n1_vaccine`: 0/1) from their attitudes,
behaviors, doctor recommendations, and demographics. Binary classification on 26,707 survey rows.

We compare **6 models**: Logistic Regression, Decision Tree, KNN, Naive Bayes, Random Forest and XGBoost. The model is chosen by cross-validation on the training rows; the test rows are only for reporting.

# 1. Load Data


``` r
# blank answers must be read as missing, or R treats "" as a category of its own
df <- read.csv("h1n1_vaccine_prediction.csv", na.strings = c("", "NA"))
str(df)
```

```
## 'data.frame':	26707 obs. of  34 variables:
##  $ unique_id                : int  0 1 2 3 4 5 6 7 8 9 ...
##  $ h1n1_worry               : int  1 3 1 1 2 3 0 1 0 2 ...
##  $ h1n1_awareness           : int  0 2 1 1 1 1 0 0 2 1 ...
##  $ antiviral_medication     : int  0 0 0 0 0 0 0 0 0 0 ...
##  $ contact_avoidance        : int  0 1 1 1 1 1 0 1 1 1 ...
##  $ bought_face_mask         : int  0 0 0 0 0 0 0 0 0 0 ...
##  $ wash_hands_frequently    : int  0 1 0 1 1 1 0 1 1 0 ...
##  $ avoid_large_gatherings   : int  0 0 0 1 1 0 0 0 1 1 ...
##  $ reduced_outside_home_cont: int  1 1 0 0 0 0 0 0 1 0 ...
##  $ avoid_touch_face         : int  1 1 0 0 1 1 0 1 1 1 ...
##  $ dr_recc_h1n1_vacc        : int  0 0 NA 0 0 0 0 1 0 0 ...
##  $ dr_recc_seasonal_vacc    : int  0 0 NA 1 0 1 0 0 0 0 ...
##  $ chronic_medic_condition  : int  0 0 1 1 0 0 0 1 0 1 ...
##  $ cont_child_undr_6_mnths  : int  0 0 0 0 0 0 0 0 0 0 ...
##  $ is_health_worker         : int  0 0 0 0 0 0 0 0 0 0 ...
##  $ has_health_insur         : int  1 1 NA NA NA NA NA 1 NA 1 ...
##  $ is_h1n1_vacc_effective   : int  3 5 3 3 3 5 4 5 4 4 ...
##  $ is_h1n1_risky            : int  1 4 1 3 3 2 1 2 1 2 ...
##  $ sick_from_h1n1_vacc      : int  2 4 1 5 2 1 1 1 1 2 ...
##  $ is_seas_vacc_effective   : int  2 4 4 5 3 5 4 4 4 4 ...
##  $ is_seas_risky            : int  1 2 1 4 1 4 2 2 2 2 ...
##  $ sick_from_seas_vacc      : int  2 4 2 1 4 4 1 1 1 2 ...
##  $ age_bracket              : chr  "55 - 64 Years" "35 - 44 Years" "18 - 34 Years" "65+ Years" ...
##  $ qualification            : chr  "< 12 Years" "12 Years" "College Graduate" "12 Years" ...
##  $ race                     : chr  "White" "White" "White" "White" ...
##  $ sex                      : chr  "Female" "Male" "Male" "Female" ...
##  $ income_level             : chr  "Below Poverty" "Below Poverty" "<= $75,000, Above Poverty" "Below Poverty" ...
##  $ marital_status           : chr  "Not Married" "Not Married" "Not Married" "Not Married" ...
##  $ housing_status           : chr  "Own" "Rent" "Own" "Rent" ...
##  $ employment               : chr  "Not in Labor Force" "Employed" "Employed" "Not in Labor Force" ...
##  $ census_msa               : chr  "Non-MSA" "MSA, Not Principle  City" "MSA, Not Principle  City" "MSA, Principle City" ...
##  $ no_of_adults             : int  0 0 2 0 1 2 0 2 1 0 ...
##  $ no_of_children           : int  0 0 0 0 0 3 0 0 0 0 ...
##  $ h1n1_vaccine             : int  0 0 0 0 0 0 0 1 0 0 ...
```

# 2. Missing Values

Several columns are missing a large fraction of values — `has_health_insur` is missing for **46%** of
respondents, `income_level` for **17%**. Too much to just drop rows, so we impute instead.


``` r
missing_counts <- colSums(is.na(df))
missing_counts <- sort(missing_counts[missing_counts > 0], decreasing = TRUE)

barplot(
  rev(missing_counts / nrow(df) * 100),
  horiz = TRUE, las = 1, cex.names = 0.6,
  main = "Missing Values by Column (%)", xlab = "% Missing"
)
```

![plot of chunk missing](figures/fig-missing-1.png)

``` r
missing_counts
```

```
##          has_health_insur              income_level         dr_recc_h1n1_vacc 
##                     12274                      4423                      2160 
##     dr_recc_seasonal_vacc            housing_status                employment 
##                      2160                      2042                      1463 
##            marital_status             qualification   chronic_medic_condition 
##                      1408                      1407                       971 
##   cont_child_undr_6_mnths          is_health_worker       sick_from_seas_vacc 
##                       820                       804                       537 
##             is_seas_risky    is_seas_vacc_effective       sick_from_h1n1_vacc 
##                       514                       462                       395 
##    is_h1n1_vacc_effective             is_h1n1_risky              no_of_adults 
##                       391                       388                       249 
##            no_of_children         contact_avoidance          avoid_touch_face 
##                       249                       208                       128 
##            h1n1_awareness                h1n1_worry    avoid_large_gatherings 
##                       116                        92                        87 
## reduced_outside_home_cont      antiviral_medication     wash_hands_frequently 
##                        82                        71                        42 
##          bought_face_mask 
##                        19
```

# 3. Target Balance: `h1n1_vaccine`

If one class dominates, a model can get high accuracy just by always predicting the majority class. We
check the split so we know to track precision/recall/F1/ROC-AUC, not just accuracy.


``` r
table(df$h1n1_vaccine)
```

```
## 
##     0     1 
## 21033  5674
```

``` r
prop.table(table(df$h1n1_vaccine))
```

```
## 
##         0         1 
## 0.7875463 0.2124537
```

``` r
barplot(
  table(df$h1n1_vaccine),
  names.arg = c("Not Vaccinated (0)", "Vaccinated (1)"),
  main = "Target Class Balance", col = c("steelblue", "darkorange")
)
```

![plot of chunk target-balance](figures/fig-target-balance-1.png)

About 79% did not get vaccinated vs. 21% who did — a real but moderate imbalance.

# 4. Split, Then Fill Missing Values

The rows are split **first** (80/20, keeping the 79/21 class balance in both parts).

**"Not answered" is information.** 46% of respondents have no health insurance answer, and they were vaccinated far less often than those who said they were insured. Filling the gap with the most common answer would record them all as insured. So for each number column with more than 1% missing, an extra `_missing` column notes who did not answer.

The gaps are then filled with the median (numbers) or the most common value (categories) of the **training rows only**. `unique_id` is dropped because it only identifies the row.


``` r
library(caret)
```

```
## Loading required package: ggplot2
```

```
## Loading required package: lattice
```

``` r
y <- factor(df$h1n1_vaccine, levels = c(0, 1), labels = c("No", "Yes"))
set.seed(42)
train_idx <- as.vector(createDataPartition(y, p = 0.8, list = FALSE))

tapply(df$h1n1_vaccine, ifelse(is.na(df$has_health_insur), "not answered", df$has_health_insur), mean)
```

```
##            0            1 not answered 
##    0.1474654    0.3177128    0.1127587
```

``` r
df_clean <- df[, setdiff(names(df), "unique_id")]
numeric_cols <- setdiff(names(df_clean)[sapply(df_clean, is.numeric)], "h1n1_vaccine")
categorical_cols <- names(df_clean)[sapply(df_clean, is.character)]
answered_all <- complete.cases(df_clean)   # respondents with no gaps at all

get_mode <- function(x) {
  ux <- na.omit(unique(x))
  ux[which.max(tabulate(match(x, ux)))]
}

for (col in numeric_cols) {
  if (mean(is.na(df_clean[[col]][train_idx])) > 0.01) {
    df_clean[[paste0(col, "_missing")]] <- as.numeric(is.na(df_clean[[col]]))
  }
  df_clean[[col]][is.na(df_clean[[col]])] <- median(df_clean[[col]][train_idx], na.rm = TRUE)
}
for (col in categorical_cols) {
  df_clean[[col]][is.na(df_clean[[col]])] <- get_mode(df_clean[[col]][train_idx])
}

cat("Remaining missing values:", sum(is.na(df_clean)), "\n")
```

```
## Remaining missing values: 0
```

``` r
cat("Numeric columns:", length(numeric_cols), " categorical columns:", length(categorical_cols), "\n")
```

```
## Numeric columns: 23  categorical columns: 9
```

# 5. Encode Categoricals & Scale Features

`model.matrix` turns each text category into 0/1 columns. Every column is then scaled using the training rows. KNN, Naive Bayes and Logistic Regression are sensitive to scale; tree-based models are not hurt by it, so one scaled set is used for all 6.


``` r
df_clean[categorical_cols] <- lapply(df_clean[categorical_cols], factor)
x_raw <- model.matrix(h1n1_vaccine ~ . - 1, data = df_clean)
cat("Feature count after encoding:", ncol(x_raw), "\n")
```

```
## Feature count after encoding: 55
```

# 6. Training and Test Rows


``` r
x_train_raw <- x_raw[train_idx, ]
x_test_raw  <- x_raw[-train_idx, ]
y_train <- y[train_idx]
y_test  <- y[-train_idx]

scaler_center <- colMeans(x_train_raw)
scaler_scale  <- apply(x_train_raw, 2, sd)
scaler_scale[scaler_scale == 0] <- 1 # avoid divide-by-zero on constant columns

x_train <- scale(x_train_raw, center = scaler_center, scale = scaler_scale)
x_test  <- scale(x_test_raw, center = scaler_center, scale = scaler_scale)

cat("Train rows:", nrow(x_train), "\n")
```

```
## Train rows: 21367
```

``` r
cat("Test rows: ", nrow(x_test), "\n")
```

```
## Test rows:  5340
```

``` r
prop.table(table(y_train))
```

```
## y_train
##        No       Yes 
## 0.7875228 0.2124772
```

# 7. Helper: Evaluate

Stores each model's metrics in a shared `results` data frame and its ROC curve in `roc_list`, so section
14 can build one comparison table and one combined ROC plot instead of repeating that code 6 times.


``` r
library(pROC)
```

```
## Type 'citation("pROC")' for a citation.
```

```
## 
## Attaching package: 'pROC'
```

```
## The following objects are masked from 'package:stats':
## 
##     cov, smooth, var
```

``` r
results <- data.frame(
  model = character(), accuracy = numeric(), precision = numeric(),
  recall = numeric(), f1 = numeric(), roc_auc = numeric()
)
roc_list <- list()

evaluate_model <- function(name, pred_class, pred_prob) {
  cm <- table(Predicted = pred_class, Actual = y_test)
  print(cm)

  tp <- cm["Yes", "Yes"]
  fp <- cm["Yes", "No"]
  fn <- cm["No", "Yes"]

  accuracy  <- mean(pred_class == y_test)
  precision <- tp / (tp + fp)
  recall    <- tp / (tp + fn)
  f1        <- 2 * precision * recall / (precision + recall)

  roc_obj <- roc(
    y_test, pred_prob,
    levels = c("No", "Yes"), direction = "<", quiet = TRUE
  )
  auc_val <- as.numeric(auc(roc_obj))

  cat(sprintf(
    "%s -> acc: %.3f, prec: %.3f, recall: %.3f, f1: %.3f, auc: %.3f\n",
    name, accuracy, precision, recall, f1, auc_val
  ))

  new_row <- list(name, accuracy, precision, recall, f1, auc_val)
  results[nrow(results) + 1, ] <<- new_row
  roc_list[[name]] <<- roc_obj
}
```

# 8. Logistic Regression

The standard baseline for binary classification — fast, interpretable coefficients.


``` r
logreg_fit <- glm(y_train ~ ., data = as.data.frame(x_train), family = binomial)

logreg_prob <- predict(
  logreg_fit, newdata = as.data.frame(x_test), type = "response"
)
logreg_class <- factor(
  ifelse(logreg_prob > 0.5, "Yes", "No"), levels = c("No", "Yes")
)

evaluate_model("Logistic Regression", logreg_class, logreg_prob)
```

```
##          Actual
## Predicted   No  Yes
##       No  3980  583
##       Yes  226  551
## Logistic Regression -> acc: 0.849, prec: 0.709, recall: 0.486, f1: 0.577, auc: 0.854
```

# 9. Decision Tree

A single tree of if/else rules — interpretable, and a building block to compare against the ensembles
below.


``` r
library(rpart)

dtree_fit <- rpart(
  y_train ~ ., data = as.data.frame(x_train),
  method = "class", control = rpart.control(maxdepth = 8)
)

dtree_test_df <- as.data.frame(x_test)
dtree_prob_mat <- predict(dtree_fit, newdata = dtree_test_df, type = "prob")
dtree_prob <- dtree_prob_mat[, "Yes"]
dtree_class <- predict(dtree_fit, newdata = dtree_test_df, type = "class")

evaluate_model("Decision Tree", dtree_class, dtree_prob)
```

```
##          Actual
## Predicted   No  Yes
##       No  3921  631
##       Yes  285  503
## Decision Tree -> acc: 0.828, prec: 0.638, recall: 0.444, f1: 0.523, auc: 0.770
```

# 10. K-Nearest Neighbors (KNN)

Classifies a point by majority vote of its `k` closest neighbors — a completely different approach from
tree/linear models. `caret::knn3` gives class probabilities needed for ROC-AUC.


``` r
knn_fit <- knn3(x_train, y_train, k = 15)

knn_prob <- predict(knn_fit, x_test, type = "prob")[, "Yes"]
knn_class <- predict(knn_fit, x_test, type = "class")

evaluate_model("KNN", knn_class, knn_prob)
```

```
##          Actual
## Predicted   No  Yes
##       No  4062  779
##       Yes  144  355
## KNN -> acc: 0.827, prec: 0.711, recall: 0.313, f1: 0.435, auc: 0.802
```

# 11. Naive Bayes

A fast probabilistic model assuming features are conditionally independent given the class — rarely true
in practice, but a cheap, useful baseline.


``` r
library(e1071)

nb_fit <- naiveBayes(x_train, y_train)

nb_prob <- predict(nb_fit, x_test, type = "raw")[, "Yes"]
nb_class <- predict(nb_fit, x_test, type = "class")

evaluate_model("Naive Bayes", nb_class, nb_prob)
```

```
##          Actual
## Predicted   No  Yes
##       No  3162  301
##       Yes 1044  833
## Naive Bayes -> acc: 0.748, prec: 0.444, recall: 0.735, f1: 0.553, auc: 0.803
```

# 13. Random Forest

An ensemble of many decision trees trained on random subsets of data/features — usually much stronger
than a single Decision Tree.


``` r
library(randomForest)
```

```
## randomForest 4.7-1.2
```

```
## Type rfNews() to see new features/changes/bug fixes.
```

```
## 
## Attaching package: 'randomForest'
```

```
## The following object is masked from 'package:ggplot2':
## 
##     margin
```

``` r
set.seed(42)
rf_fit <- randomForest(x_train, y_train, ntree = 200, importance = TRUE)

rf_prob <- predict(rf_fit, x_test, type = "prob")[, "Yes"]
rf_class <- predict(rf_fit, x_test, type = "class")

evaluate_model("Random Forest", rf_class, rf_prob)
```

```
##          Actual
## Predicted   No  Yes
##       No  4046  630
##       Yes  160  504
## Random Forest -> acc: 0.852, prec: 0.759, recall: 0.444, f1: 0.561, auc: 0.857
```

# 14. XGBoost

Builds trees one after another, each correcting the errors of those before it. Deep trees can memorise the training rows, so the depth and learning rate are chosen by 5-fold cross-validation on the training rows.


``` r
library(xgboost)
```

```
## Warning: package 'xgboost' was built under R version 4.4.3
```

``` r
set.seed(0)
folds <- createFolds(y_train, k = 5)      # the rows held out in each fold
y_num <- as.numeric(y_train) - 1
auc_of <- function(actual, prob) as.numeric(auc(roc(actual, prob, levels = c("No", "Yes"), direction = "<", quiet = TRUE)))

# probability for every training row from a model that did not see it
out_of_fold <- function(fit_predict) {
  p <- numeric(length(y_train))
  for (held in folds) p[held] <- fit_predict(-held, held)
  p
}
cv_auc <- function(p) mean(sapply(folds, function(held) auc_of(y_train[held], p[held])))

train_xgb <- function(rows, depth, rate) {
  xgb.train(params = list(objective = "binary:logistic", max_depth = depth, learning_rate = rate),
            data = xgb.DMatrix(x_train[rows, ], label = y_num[rows]), nrounds = 200)
}
xgb_fold <- function(depth, rate) function(fit, held) predict(train_xgb(fit, depth, rate), x_train[held, ])

grid <- expand.grid(max_depth = c(2, 3, 4, 6), learning_rate = c(0.05, 0.1))
grid$cv_roc_auc <- mapply(function(d, r) cv_auc(out_of_fold(xgb_fold(d, r))), grid$max_depth, grid$learning_rate)
grid
```

```
##   max_depth learning_rate cv_roc_auc
## 1         2          0.05  0.8601926
## 2         3          0.05  0.8650221
## 3         4          0.05  0.8660635
## 4         6          0.05  0.8636843
## 5         2          0.10  0.8637933
## 6         3          0.10  0.8658331
## 7         4          0.10  0.8652155
## 8         6          0.10  0.8572577
```

``` r
best <- grid[which.max(grid$cv_roc_auc), ]

set.seed(42)
xgb_fit <- train_xgb(seq_along(y_train), best$max_depth, best$learning_rate)

xgb_prob <- predict(xgb_fit, x_test)
xgb_class <- factor(ifelse(xgb_prob > 0.5, "Yes", "No"), levels = c("No", "Yes"))

evaluate_model("XGBoost", xgb_class, xgb_prob)
```

```
##          Actual
## Predicted   No  Yes
##       No  3987  579
##       Yes  219  555
## XGBoost -> acc: 0.851, prec: 0.717, recall: 0.489, f1: 0.582, auc: 0.863
```

# 15. Model Comparison

**ROC-AUC is the headline measure:** answering "No" for everyone is already 79% accurate, while ROC-AUC shows how well a model ranks vaccinated above unvaccinated respondents.

The model is chosen by `cv_roc_auc`, worked out on the **training rows**. The other columns are the test rows, which are for reporting, not for choosing.


``` r
as_df <- function(rows) as.data.frame(x_train[rows, ])
set.seed(42)
cv_scores <- c(
  "Logistic Regression" = cv_auc(out_of_fold(function(fit, held)
    predict(glm(y_train[fit] ~ ., data = as_df(fit), family = binomial), as_df(held), type = "response"))),
  "Decision Tree" = cv_auc(out_of_fold(function(fit, held)
    predict(rpart(y_train[fit] ~ ., data = as_df(fit), method = "class", control = rpart.control(maxdepth = 8)),
            as_df(held), type = "prob")[, "Yes"])),
  "KNN" = cv_auc(out_of_fold(function(fit, held)
    predict(knn3(x_train[fit, ], y_train[fit], k = 15), x_train[held, ], type = "prob")[, "Yes"])),
  "Naive Bayes" = cv_auc(out_of_fold(function(fit, held)
    predict(naiveBayes(x_train[fit, ], y_train[fit]), x_train[held, ], type = "raw")[, "Yes"])),
  "Random Forest" = cv_auc(out_of_fold(function(fit, held)
    predict(randomForest(x_train[fit, ], y_train[fit], ntree = 200), x_train[held, ], type = "prob")[, "Yes"])),
  "XGBoost" = best$cv_roc_auc
)

results$cv_roc_auc <- cv_scores[results$model]
results <- results[order(-results$cv_roc_auc), ]
results
```

```
##                 model  accuracy precision    recall        f1   roc_auc
## 6             XGBoost 0.8505618 0.7170543 0.4894180 0.5817610 0.8627055
## 1 Logistic Regression 0.8485019 0.7091377 0.4858907 0.5766614 0.8543477
## 5       Random Forest 0.8520599 0.7590361 0.4444444 0.5606229 0.8566352
## 3                 KNN 0.8271536 0.7114228 0.3130511 0.4347826 0.8022442
## 4         Naive Bayes 0.7481273 0.4437933 0.7345679 0.5533045 0.8031050
## 2       Decision Tree 0.8284644 0.6383249 0.4435626 0.5234131 0.7701152
##   cv_roc_auc
## 6  0.8660635
## 1  0.8576833
## 5  0.8560872
## 3  0.7991172
## 4  0.7886490
## 2  0.7664976
```

## 15.1 Metric Comparison Bar Chart


``` r
metric_cols <- c("accuracy", "precision", "recall", "f1", "roc_auc")
metrics_matrix <- t(as.matrix(results[, metric_cols]))
colnames(metrics_matrix) <- results$model

par(mar = c(9, 4, 3, 1))   # room for the model names

barplot(
  metrics_matrix, beside = TRUE, ylim = c(0, 1),
  col = rainbow(5), las = 2, cex.names = 0.7,
  legend.text = rownames(metrics_matrix),
  args.legend = list(x = "bottomright", cex = 0.6),
  main = "Model Comparison Across Metrics"
)
```

![plot of chunk comparison-plot](figures/fig-comparison-plot-1.png)

## 15.2 ROC Curves

A curve closer to the top-left corner (further from the diagonal "random guess" line) means a better
model across all classification thresholds.


``` r
roc_list <- roc_list[results$model]   # same order as the legend
plot(roc_list[[1]], col = 1, main = "ROC Curves — All Models")
for (i in seq_along(roc_list)[-1]) {
  plot(roc_list[[i]], col = i, add = TRUE)
}
legend(
  "bottomright",
  legend = paste0(results$model, " (AUC=", round(results$roc_auc, 3), ")"),
  col = seq_along(roc_list), lwd = 2, cex = 0.6
)
```

![plot of chunk roc-plot](figures/fig-roc-plot-1.png)

# 16. Feature Importance (Best Tree-Based Model)

Shows which survey questions and demographics the model relies on. It does not show what causes people to get vaccinated.


``` r
xgb_importance <- xgb.importance(model = xgb_fit)
xgb.plot.importance(
  xgb_importance[1:15, ],
  main = "XGBoost — Top 15 Feature Importances"
)
```

![plot of chunk xgb-importance](figures/fig-xgb-importance-1.png)

# 17. Choose the Decision Threshold

A model gives a probability; the threshold turns it into yes or no. At the default of 0.5 about half of the vaccinated are missed.

To choose a better one **without using the test rows**, each training row is scored by a model that did not see it, and the threshold with the best F1 is kept.


``` r
train_prob <- out_of_fold(xgb_fold(best$max_depth, best$learning_rate))

scores_at <- function(t, actual, prob) {
  flagged <- prob >= t
  tp <- sum(flagged & actual == "Yes")
  precision <- tp / max(sum(flagged), 1)
  recall <- tp / sum(actual == "Yes")
  data.frame(threshold = t, precision = precision, recall = recall,
             f1 = if (tp == 0) 0 else 2 * precision * recall / (precision + recall))
}

threshold_results <- do.call(rbind, lapply(seq(0.1, 0.85, by = 0.05), scores_at, actual = y_train, prob = train_prob))
threshold_results
```

```
##    threshold precision    recall        f1
## 1       0.10 0.3821644 0.8929515 0.5352522
## 2       0.15 0.4559904 0.8341410 0.5896458
## 3       0.20 0.5054961 0.7799559 0.6134257
## 4       0.25 0.5500330 0.7337004 0.6287278
## 5       0.30 0.5909264 0.6828194 0.6335581
## 6       0.35 0.6294594 0.6334802 0.6314634
## 7       0.40 0.6675063 0.5837004 0.6227967
## 8       0.45 0.7014883 0.5398678 0.6101568
## 9       0.50 0.7337240 0.4964758 0.5922228
## 10      0.55 0.7660044 0.4585903 0.5737118
## 11      0.60 0.7980008 0.4220264 0.5520818
## 12      0.65 0.8212018 0.3702643 0.5103993
## 13      0.70 0.8409624 0.3156388 0.4590006
## 14      0.75 0.8674873 0.2638767 0.4046614
## 15      0.80 0.8919450 0.2000000 0.3267362
## 16      0.85 0.9158050 0.1365639 0.2376845
```

``` r
best_threshold <- round(threshold_results$threshold[which.max(threshold_results$f1)], 2)
cat("Chosen threshold:", best_threshold, "\n")
```

```
## Chosen threshold: 0.3
```


``` r
plot(threshold_results$threshold, threshold_results$precision, type = "b", col = "steelblue", ylim = c(0, 1),
     xlab = "Threshold", ylab = "Score", main = "XGBoost on training rows: precision, recall and F1")
lines(threshold_results$threshold, threshold_results$recall, type = "b", col = "darkorange")
lines(threshold_results$threshold, threshold_results$f1, type = "b", col = "seagreen")
abline(v = c(0.5, best_threshold), lty = c(2, 3))
legend("bottomleft", legend = c("Precision", "Recall", "F1", "Default (0.5)", "Chosen"),
       col = c("steelblue", "darkorange", "seagreen", "black", "black"), lty = c(1, 1, 1, 2, 3), cex = 0.7)
```

![plot of chunk threshold-plot](figures/fig-threshold-plot-1.png)

# 18. Check the Threshold on the Test Rows

The test rows had no say in the choice.


``` r
do.call(rbind, lapply(c(0.5, best_threshold), scores_at, actual = y_test, prob = xgb_prob))
```

```
##   threshold precision    recall        f1
## 1       0.5 0.7170543 0.4894180 0.5817610
## 2       0.3 0.5873749 0.6728395 0.6272092
```

``` r
for (t in c(0.5, best_threshold)) {
  pred_t <- factor(ifelse(xgb_prob >= t, "Yes", "No"), levels = c("No", "Yes"))
  cat("--- Threshold =", t, "---\n")
  print(table(Predicted = pred_t, Actual = y_test))
}
```

```
## --- Threshold = 0.5 ---
##          Actual
## Predicted   No  Yes
##       No  3987  579
##       Yes  219  555
## --- Threshold = 0.3 ---
##          Actual
## Predicted   No  Yes
##       No  3670  371
##       Yes  536  763
```

## 18.1 Can the Percentage Be Taken at Face Value?

The first table groups test respondents by the model's score and compares it with the share actually vaccinated. The second figure measures the model only on test respondents who **answered every question**.


``` r
band <- cut(xgb_prob, c(0, 0.1, 0.25, 0.5, 0.75, 1))
data.frame(people = as.vector(table(band)),
           model_score = round(as.vector(tapply(xgb_prob, band, mean)), 2),
           share_vaccinated = round(as.vector(tapply(y_test == "Yes", band, mean)), 2),
           row.names = levels(band))
```

```
##            people model_score share_vaccinated
## (0,0.1]      2618        0.05             0.04
## (0.1,0.25]   1218        0.16             0.17
## (0.25,0.5]    730        0.36             0.36
## (0.5,0.75]    440        0.62             0.61
## (0.75,1]      334        0.85             0.86
```

``` r
answered <- answered_all[-train_idx]
cat("Answered everything:", sum(answered), "of", length(answered), "test respondents, ROC AUC",
    round(auc_of(y_test[answered], xgb_prob[answered]), 3), "\n")
```

```
## Answered everything: 2399 of 5340 test respondents, ROC AUC 0.858
```

# 19. Save the Model

Saves the XGBoost model with what is needed to prepare a new row for it.


``` r
xgb.save(xgb_fit, "xgb_model.json")
```

```
## [1] TRUE
```

``` r
saveRDS(list(columns = colnames(x_raw), center = scaler_center, scale = scaler_scale,
             threshold = best_threshold), "model_info.rds")

cat("Model and preparation details saved.\n")
```

```
## Model and preparation details saved.
```

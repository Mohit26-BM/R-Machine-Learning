# Predicting Concrete Strength



# Goal

Predict the **compressive strength** of concrete (in MPa) from the amounts in the mix and its age in days. Strength is normally measured by crushing samples weeks after casting, so a good estimate beforehand saves time and trial batches.

**Data:** Yeh, I. (1998), *Concrete Compressive Strength*, UCI Machine Learning Repository, <https://doi.org/10.24432/C5PK67>, licensed CC BY 4.0. 1,030 laboratory samples; ingredients are in kg per cubic metre.

# 1. Load and Check


``` r
source("models.R")

raw <- read.csv("concrete_data.csv")
names(raw) <- trimws(names(raw))
str(raw)
```

```
## 'data.frame':	1030 obs. of  9 variables:
##  $ cement          : num  540 540 332 332 199 ...
##  $ slag            : num  0 0 142 142 132 ...
##  $ ash             : num  0 0 0 0 0 0 0 0 0 0 ...
##  $ water           : num  162 162 228 228 192 228 228 228 228 228 ...
##  $ superplasticizer: num  2.5 2.5 0 0 0 0 0 0 0 0 ...
##  $ coarseagg       : num  1040 1055 932 932 978 ...
##  $ fineagg         : num  676 676 594 594 826 ...
##  $ age             : int  28 28 270 365 360 90 365 28 28 28 ...
##  $ strength        : num  80 61.9 40.3 41 44.3 ...
```

``` r
cat("Missing values:", sum(is.na(raw)), "\n")
```

```
## Missing values: 0
```

``` r
cat("Exact duplicate rows:", sum(duplicated(raw)), "\n")
```

```
## Exact duplicate rows: 25
```

``` r
d <- load_data()
cat("Rows kept:", nrow(d), "\n")
```

```
## Rows kept: 1005
```

**The same mix appears many times.** Rows with identical ingredient amounts are one mix, usually tested at several ages.


``` r
mix <- mix_id(d)
per_mix <- table(mix)
cat("Different mixes:", length(per_mix), "\n")
```

```
## Different mixes: 427
```

``` r
cat("Rows whose mix appears more than once:", sum(per_mix[per_mix > 1]), "of", nrow(d), "\n")
```

```
## Rows whose mix appears more than once: 759 of 1005
```

This matters for testing. If a mix is tested at 7 days in the training rows and at 28 days in the test rows, a model only has to remember the mix. In real use the mix is **new**, so **every mix is kept wholly in training or wholly in testing**.

# 2. Explore


``` r
hist(d$strength, breaks = 30, main = "Compressive Strength", xlab = "Strength (MPa)", col = "steelblue")
```

![plot of chunk strength](figures/fig-strength-1.png)

``` r
summary(d$strength)
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
##    2.33   23.52   33.80   35.25   44.87   82.60
```


``` r
boxplot(strength ~ age, data = d, xlab = "Age (days)", ylab = "Strength (MPa)",
        main = "Strength by age at testing", col = "gray85")
```

![plot of chunk age](figures/fig-age-1.png)

Strength rises quickly over the first weeks. The lower boxes at later ages do **not** mean concrete weakens: different mixes were tested at different ages, so the boxes do not compare like with like.


``` r
f <- add_features(d)
plot(f$water_binder[f$age == 28], f$strength[f$age == 28], pch = 16, col = rgb(0.15, 0.4, 0.6, 0.5),
     xlab = "Water / binder (by weight)", ylab = "Strength at 28 days (MPa)",
     main = "Less water per binder, stronger concrete")
```

![plot of chunk water-binder](figures/fig-water-binder-1.png)


``` r
round(sort(cor(f[, c(FEATURES, "strength")])[, "strength"], decreasing = TRUE), 2)
```

```
##         strength           binder          log_age           cement 
##             1.00             0.60             0.56             0.49 
## superplasticizer              age             slag              ash 
##             0.34             0.34             0.10            -0.08 
##        coarseagg          fineagg            water     water_binder 
##            -0.14            -0.19            -0.27            -0.61
```

Three extra inputs are built from the raw amounts: the **binder** (cement + slag + fly ash), the **water/binder ratio**, and the **logarithm of age**.

# 3. How the Models Are Tested

* **Five-fold cross-validation, repeated five times**, so every mix is tested five times and the result does not depend on one lucky split.
* **Folds are made of mixes**, not rows.
* Each model **chooses its own settings using only its training rows** (a second, inner cross-validation), so test rows never influence a choice.

Two baselines show what a model has to beat: the average strength, and the engineer's rule of thumb that strength depends on the water/binder ratio and age.


``` r
library(parallel)

repeats <- 5
jobs <- expand.grid(fold = 1:5, repetition = 1:repeats)
fold_table <- sapply(1:repeats, function(r) group_folds(mix, 5, seed = 100 + r))

run_job <- function(j) {
  source("models.R")
  r <- jobs$repetition[j]
  test <- fold_table[, r] == jobs$fold[j]
  predictions <- sapply(MODELS, function(fit) fit(d[!test, ])(d[test, ]))
  data.frame(row = which(test), repetition = r, predictions, check.names = FALSE)
}

cl <- makeCluster(max(1, min(10, detectCores() - 2)))
here <- getwd()
clusterExport(cl, c("jobs", "fold_table", "d", "here"), envir = environment())
invisible(clusterEvalQ(cl, setwd(here)))
environment(run_job) <- globalenv()
out <- do.call(rbind, parLapply(cl, seq_len(nrow(jobs)), run_job))
stopCluster(cl)

cat("Test predictions per model:", nrow(out), "\n")
```

```
## Test predictions per model: 5025
```

# 4. Results


``` r
score <- function(model) {
  per_repeat <- sapply(1:repeats, function(r) {
    part <- out[out$repetition == r, ]
    actual <- d$strength[part$row]
    error <- actual - part[[model]]
    c(RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)),
      R2 = 1 - sum(error^2) / sum((actual - mean(actual))^2))
  })
  data.frame(model = model, RMSE = mean(per_repeat["RMSE", ]), RMSE_sd = sd(per_repeat["RMSE", ]),
             MAE = mean(per_repeat["MAE", ]), R2 = mean(per_repeat["R2", ]))
}

results <- do.call(rbind, lapply(names(MODELS), score))
results <- results[order(results$RMSE), ]
results[, -1] <- round(results[, -1], 3)
print(results, row.names = FALSE)
```

```
##                    model   RMSE RMSE_sd    MAE     R2
##                  XGBoost  5.437   0.211  3.744  0.888
##            Random forest  5.493   0.173  3.857  0.886
##           Neural network  5.752   0.237  4.088  0.875
##        Linear regression  7.131   0.037  5.562  0.808
##                    Lasso  7.161   0.042  5.572  0.806
##                    Ridge  7.203   0.029  5.559  0.804
##  Water/binder + age rule  8.361   0.018  6.429  0.736
##       Average (no model) 16.319   0.025 13.184 -0.005
```

``` r
best <- results$model[1]
cat("Lowest error:", best, "\n")
```

```
## Lowest error: XGBoost
```

`RMSE` and `MAE` are typical errors in MPa (lower is better); `RMSE_sd` shows how much RMSE moved between the five repeats.


``` r
par(mar = c(4, 11, 3, 1))
barplot(rev(results$RMSE), names.arg = rev(results$model), horiz = TRUE, las = 1, col = "steelblue",
        xlab = "RMSE (MPa), lower is better", main = "Error on unseen mixes")
```

![plot of chunk results-plot](figures/fig-results-plot-1.png)

## 4.1 What a Random Split Would Have Claimed

The same two tree models, tested the careless way: rows shuffled at random, so ages of one mix land on both sides.


``` r
random_split <- function(fit_with, settings) {
  set.seed(1)
  fold <- sample(rep(1:5, length.out = nrow(d)))
  predicted <- numeric(nrow(d))
  for (k in 1:5) predicted[fold == k] <- fit_with(d[fold != k, ], settings)(d[fold == k, ])
  rmse(d$strength, predicted)
}

leak <- data.frame(
  model = c("Random forest", "XGBoost"),
  random_split_RMSE = c(random_split(fit_forest_with, data.frame(mtry = 5)),
                        random_split(fit_boost_with, data.frame(max_depth = 4, nrounds = 700))),
  unseen_mix_RMSE = results$RMSE[match(c("Random forest", "XGBoost"), results$model)]
)
leak[, -1] <- round(leak[, -1], 2)
leak
```

```
##           model random_split_RMSE unseen_mix_RMSE
## 1 Random forest              4.79            5.49
## 2       XGBoost              4.15            5.44
```

The random split makes the models look better than they would be on a new mix.

# 5. A Closer Look at the Best Model


``` r
mean_prediction <- tapply(out[[best]], out$row, mean)
predicted <- as.numeric(mean_prediction[as.character(seq_len(nrow(d)))])

plot(d$strength, predicted, pch = 16, col = rgb(0.15, 0.4, 0.6, 0.4),
     xlab = "Measured strength (MPa)", ylab = "Predicted (MPa)",
     main = paste(best, "on unseen mixes"))
abline(0, 1, col = "red")
```

![plot of chunk predicted-actual](figures/fig-predicted-actual-1.png)

Points far to the right mostly fall below the line: the **strongest concretes are underestimated**.


``` r
age_group <- cut(d$age, c(0, 3, 7, 14, 28, 90, 365), labels = c("1-3", "7", "14", "28", "29-90", "91-365"))
data.frame(age_days = levels(age_group), rows = as.vector(table(age_group)),
           typical_error_MPa = round(as.vector(tapply(abs(d$strength - predicted), age_group, mean)), 1))
```

```
##   age_days rows typical_error_MPa
## 1      1-3  131               2.8
## 2        7  122               3.4
## 3       14   62               3.7
## 4       28  419               3.6
## 5    29-90  140               4.1
## 6   91-365  131               3.5
```

## 5.1 How Far Off Can It Be?

For design work a range is more useful than one number. Each test fold gets the error size that covered 90% of predictions in the **other** folds, and we count how often the truth falls inside.


``` r
error <- abs(d$strength[out$row] - out[[best]])
group <- paste(out$repetition, unlist(lapply(seq_len(nrow(jobs)), function(j)
  rep(j, sum(fold_table[, jobs$repetition[j]] == jobs$fold[j])))))
inside <- unlist(lapply(unique(group), function(g) error[group == g] <= quantile(error[group != g], 0.9)))

band <- as.numeric(quantile(error, 0.9))
cat("90% of predictions are within +/-", round(band, 1), "MPa\n")
```

```
## 90% of predictions are within +/- 8.6 MPa
```

``` r
cat("Share of unseen-mix rows inside their range:", round(mean(inside), 3), "\n")
```

```
## Share of unseen-mix rows inside their range: 0.9
```

## 5.2 Which Inputs Matter?

Each input is shuffled in turn in the test rows; the rise in error shows how much the model relied on it.


``` r
fold <- fold_table[, 1]
fit_best <- MODELS[[best]]
set.seed(7)
rise <- matrix(0, nrow = 5, ncol = length(INGREDIENTS) + 1, dimnames = list(NULL, c(INGREDIENTS, "age")))
for (k in 1:5) {
  model <- fit_best(d[fold != k, ])
  test <- d[fold == k, ]
  base <- rmse(test$strength, model(test))
  for (input in colnames(rise)) {
    rise[k, input] <- mean(replicate(10, {
      shuffled <- test
      shuffled[[input]] <- sample(shuffled[[input]])
      rmse(test$strength, model(shuffled))
    })) - base
  }
}
importance <- sort(colMeans(rise))
par(mar = c(4, 9, 3, 1))
barplot(importance, horiz = TRUE, las = 1, col = "steelblue",
        xlab = "Rise in RMSE when shuffled (MPa)", main = "What the model relies on")
```

![plot of chunk importance](figures/fig-importance-1.png)

``` r
round(rev(importance), 2)
```

```
##           cement              age             slag            water 
##            11.80             9.89             6.15             3.43 
##              ash          fineagg superplasticizer        coarseagg 
##             2.47             0.46             0.23             0.20
```

This shows what the model uses, not a controlled experiment on concrete: the ingredients were not varied one at a time.

# 6. Save the Final Model

The chosen model is fitted on all rows, choosing its settings by the same grouped cross-validation.


``` r
final <- MODELS[[best]](d)
ranges <- sapply(d[, c(INGREDIENTS, "age")], range)
saveRDS(list(name = best, predict = final, band = band, ranges = ranges), "strength_model.rds")
cat("Saved:", best, "\n")
```

```
## Saved: XGBoost
```

# 7. Limits

* Laboratory samples from one collection. Other cements, aggregates, curing temperatures or sample shapes can behave differently.
* The data has no information on curing conditions, which strongly affect strength.
* The strongest concretes tend to be underestimated.
* The model should not be used outside the range of mixes it has seen, and never in place of testing for anything structural.

# Which Bean Is It?



# Goal

Tell **seven types of dry bean** apart from measurements of a photograph of each bean: its size and shape. Sorting seed by eye is slow, and mixed lots sell for less.

**Data:** *Dry Bean Dataset* (2020), UCI Machine Learning Repository, <https://doi.org/10.24432/C50S4B>, licensed CC BY 4.0. Introduced by Koklu, M. and Ozkan, I. A. (2020), *Computers and Electronics in Agriculture*. 13,611 beans, 16 measurements each.

# 1. Load and Check


``` r
source("models.R")
raw <- read.csv("dry_beans.csv")
d <- load_data()
cat("Rows:", nrow(raw), "  exact duplicates removed:", nrow(raw) - nrow(d), "  missing values:", sum(is.na(raw)), "\n")
```

```
## Rows: 13611   exact duplicates removed: 68   missing values: 0
```

``` r
table(d$Class)
```

```
## 
## BARBUNYA   BOMBAY     CALI DERMASON    HOROZ    SEKER     SIRA 
##     1322      522     1630     3546     1860     2027     2636
```

``` r
str(d)
```

```
## 'data.frame':	13543 obs. of  17 variables:
##  $ Area           : int  28395 28734 29380 30008 30140 30279 30477 30519 30685 30834 ...
##  $ Perimeter      : num  610 638 624 646 620 ...
##  $ MajorAxisLength: num  208 201 213 211 202 ...
##  $ MinorAxisLength: num  174 183 176 183 190 ...
##  $ AspectRation   : num  1.2 1.1 1.21 1.15 1.06 ...
##  $ Eccentricity   : num  0.55 0.412 0.563 0.499 0.334 ...
##  $ ConvexArea     : int  28715 29172 29690 30724 30417 30600 30970 30847 31044 31120 ...
##  $ EquivDiameter  : num  190 191 193 195 196 ...
##  $ Extent         : num  0.764 0.784 0.778 0.783 0.773 ...
##  $ Solidity       : num  0.989 0.985 0.99 0.977 0.991 ...
##  $ roundness      : num  0.958 0.887 0.948 0.904 0.985 ...
##  $ Compactness    : num  0.913 0.954 0.909 0.928 0.971 ...
##  $ ShapeFactor1   : num  0.00733 0.00698 0.00724 0.00702 0.0067 ...
##  $ ShapeFactor2   : num  0.00315 0.00356 0.00305 0.00321 0.00366 ...
##  $ ShapeFactor3   : num  0.834 0.91 0.826 0.862 0.942 ...
##  $ ShapeFactor4   : num  0.999 0.998 0.999 0.994 0.999 ...
##  $ Class          : Factor w/ 7 levels "BARBUNYA","BOMBAY",..: 6 6 6 6 6 6 6 6 6 6 ...
```

The file is sorted by bean type, so it is never split by position: every split below is shuffled, with each type in the same proportion.

# 2. Explore


``` r
par(mfrow = c(1, 2), mar = c(7, 4, 3, 1))
boxplot(Area ~ Class, data = d, las = 2, xlab = "", main = "Size", col = "gray85", outline = FALSE)
boxplot(AspectRation ~ Class, data = d, las = 2, xlab = "", ylab = "Length / width", main = "Shape", col = "gray85", outline = FALSE)
```

![plot of chunk sizes](figures/fig-sizes-1.png)

Bombay beans are far larger than the rest. Others differ mainly in shape, and some overlap a lot.

## 2.1 Many Measurements Say the Same Thing


``` r
r <- cor(features_of(d))
pairs <- which(abs(r) > 0.95 & upper.tri(r), arr.ind = TRUE)
cat("Pairs of measurements with correlation above 0.95:", nrow(pairs), "\n")
```

```
## Pairs of measurements with correlation above 0.95: 15
```

``` r
parts <- prcomp(features_of(d), center = TRUE, scale. = TRUE)
explained <- cumsum(parts$sdev^2) / sum(parts$sdev^2)
round(explained[1:8], 3)
```

```
## [1] 0.555 0.819 0.899 0.950 0.978 0.989 0.996 0.999
```

A few **principal components** (combinations of the measurements) carry almost all the variation.


``` r
set.seed(1)
shown <- sample(nrow(d), 3000)
colours <- hcl.colors(nlevels(d$Class), "Dark 3")
discriminant <- lda(scale(features_of(d)), d$Class)
where <- predict(discriminant)$x
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot(parts$x[shown, 1:2], col = colours[d$Class[shown]], pch = 16, cex = 0.5, main = "PCA: largest variation")
plot(where[shown, 1:2], col = colours[d$Class[shown]], pch = 16, cex = 0.5, main = "LDA: best separation")
legend("topright", levels(d$Class), col = colours, pch = 16, cex = 0.7)
```

![plot of chunk projection](figures/fig-projection-1.png)

These pictures are only for looking. The models below work out any scaling from their training rows alone.

# 3. Choosing and Testing

* **20% of the beans are set aside** as the test set, used once at the end.
* Each method's settings are chosen by **five-fold cross-validation** on the other 80%.
* The method is also chosen by cross-validation, not by the test scores.


``` r
test_rows <- stratified_folds(d$Class, 5, seed = 42) == 1
train <- d[!test_rows, ]
test <- d[test_rows, ]
cat("Training beans:", nrow(train), "  test beans:", nrow(test), "\n")
```

```
## Training beans: 10831   test beans: 2712
```


``` r
library(parallel)

fold <- stratified_folds(train$Class, 5, seed = 7)
jobs <- do.call(rbind, lapply(names(MODELS), function(name)
  expand.grid(model = name, setting = seq_len(nrow(MODELS[[name]]$grid)), fold = 1:5, stringsAsFactors = FALSE)))

run_job <- function(j) {
  m <- MODELS[[jobs$model[j]]]
  held <- fold == jobs$fold[j]
  predicted <- m$fit(train[!held, ], m$grid[jobs$setting[j], , drop = FALSE])(train[held, ])
  c(accuracy = accuracy(train$Class[held], predicted), macro_f1 = macro_f1(train$Class[held], predicted))
}

cl <- makeCluster(max(1, min(10, detectCores() - 2)))
here <- getwd()
clusterExport(cl, "here", envir = environment())
invisible(clusterEvalQ(cl, { setwd(here); source("models.R") }))
clusterExport(cl, c("train", "fold", "jobs"), envir = environment())
environment(run_job) <- globalenv()
jobs <- cbind(jobs, do.call(rbind, parLapplyLB(cl, seq_len(nrow(jobs)), run_job)))
stopCluster(cl)

by_setting <- aggregate(cbind(accuracy, macro_f1) ~ model + setting, data = jobs, FUN = mean)
chosen <- lapply(names(MODELS), function(name) {
  rows <- by_setting[by_setting$model == name, ]
  rows[which.max(rows$accuracy), ]
})
names(chosen) <- names(MODELS)
settings_of <- function(name) MODELS[[name]]$grid[chosen[[name]]$setting, , drop = FALSE]
for (name in names(MODELS)[-(1:2)]) {
  s <- settings_of(name)
  cat(name, ":", paste(names(s), "=", unlist(s), collapse = ", "), "\n")
}
```

```
## Logistic regression : decay = 0.001 
## K nearest neighbours : k = 9 
## Support vector machine : cost = 100, gamma = 0.02 
## Random forest : mtry = 6 
## XGBoost : max_depth = 5, nrounds = 150
```

# 4. Results


``` r
fitted_models <- lapply(names(MODELS), function(name) MODELS[[name]]$fit(train, settings_of(name)))
names(fitted_models) <- names(MODELS)
predicted <- lapply(fitted_models, function(model) model(test))

results <- data.frame(
  model = names(MODELS),
  cv_accuracy = sapply(chosen, function(x) x$accuracy),
  test_accuracy = sapply(predicted, function(p) accuracy(test$Class, p)),
  test_macro_f1 = sapply(predicted, function(p) macro_f1(test$Class, p)),
  row.names = NULL
)
results <- results[order(-results$cv_accuracy), ]
results[, -1] <- round(results[, -1], 4)
print(results, row.names = FALSE)
```

```
##                        model cv_accuracy test_accuracy test_macro_f1
##       Support vector machine      0.9315        0.9274        0.9407
##                      XGBoost      0.9278        0.9240        0.9379
##                Random forest      0.9269        0.9196        0.9336
##          Logistic regression      0.9267        0.9229        0.9360
##         K nearest neighbours      0.9245        0.9185        0.9334
##    Linear discriminant (LDA)      0.9032        0.9067        0.9233
##  Most common type (no model)      0.2618        0.2618        0.0593
```

``` r
best <- results$model[1]
cat("Chosen by cross-validation:", best, "\n")
```

```
## Chosen by cross-validation: Support vector machine
```

`macro_f1` averages the score of each bean type, so the rare types count as much as the common ones.


``` r
par(mar = c(4, 13, 3, 1))
shown <- results[results$test_accuracy > 0.5, ]
plot(rev(shown$test_accuracy), seq_len(nrow(shown)), pch = 16, cex = 1.5, col = "steelblue", yaxt = "n",
     xlab = "Test accuracy", ylab = "", main = "Models on unseen beans")
axis(2, seq_len(nrow(shown)), rev(shown$model), las = 1)
grid(ny = NA)
```

![plot of chunk results-plot](figures/fig-results-plot-1.png)


``` r
n_test <- nrow(test)
top <- max(results$test_accuracy)
cat("A 95% range for an accuracy of", round(top, 3), "on", n_test, "beans is about +/-",
    round(1.96 * sqrt(top * (1 - top) / n_test), 3), "\n")
```

```
## A 95% range for an accuracy of 0.927 on 2712 beans is about +/- 0.01
```

Differences between models that are smaller than this range could easily come from which beans landed in the test set.

# 5. Where the Mistakes Are


``` r
answer <- predicted[[best]]
confusion <- table(actual = test$Class, predicted = answer)
confusion
```

```
##           predicted
## actual     BARBUNYA BOMBAY CALI DERMASON HOROZ SEKER SIRA
##   BARBUNYA      248      0    8        0     2     1    6
##   BOMBAY          0    105    0        0     0     0    0
##   CALI            8      0  309        0     6     0    3
##   DERMASON        0      0    0      664     0    12   34
##   HOROZ           0      0    4        3   353     0   12
##   SEKER           2      0    0        6     0   388   10
##   SIRA            2      0    0       63     8     7  448
```

``` r
per_type <- data.frame(beans = as.vector(table(test$Class)),
                       found = round(diag(confusion) / rowSums(confusion), 3),
                       right_when_named = round(diag(confusion) / colSums(confusion), 3))
per_type
```

```
##          beans found right_when_named
## BARBUNYA   265 0.936            0.954
## BOMBAY     105 1.000            1.000
## CALI       326 0.948            0.963
## DERMASON   710 0.935            0.902
## HOROZ      372 0.949            0.957
## SEKER      406 0.956            0.951
## SIRA       528 0.848            0.873
```


``` r
wrong <- confusion
diag(wrong) <- 0
mixed <- wrong + t(wrong)
worst <- which(mixed == max(mixed), arr.ind = TRUE)[1, ]
cat("Most often confused:", levels(test$Class)[worst[1]], "and", levels(test$Class)[worst[2]], "-",
    mixed[worst[1], worst[2]], "of", sum(wrong), "mistakes\n")
```

```
## Most often confused: SIRA and DERMASON - 97 of 197 mistakes
```

# 6. Send the Doubtful Beans to a Person

A sorter need not answer for every bean. The model also gives a probability; below a chosen level, the bean is set aside to be checked by hand.

Here the answer is the type with the highest probability. For a support vector machine this can differ slightly from its usual answer, so the first row below need not equal the accuracy above exactly.


``` r
with_probability <- if (best == "Support vector machine") {
  fit_svm(train, settings_of(best), with_probability = TRUE)
} else fitted_models[[best]]
p <- with_probability(test, probability = TRUE)
confidence <- apply(p, 1, max)
by_probability <- factor(colnames(p)[max.col(p)], levels = levels(test$Class))

do.call(rbind, lapply(c(0, 0.6, 0.8, 0.9, 0.95, 0.99), function(level) {
  sure <- confidence >= level
  data.frame(minimum_probability = level, share_answered = round(mean(sure), 3),
             accuracy_on_those = round(accuracy(test$Class[sure], by_probability[sure]), 4))
}))
```

```
##   minimum_probability share_answered accuracy_on_those
## 1                0.00          1.000            0.9251
## 2                0.60          0.952            0.9462
## 3                0.80          0.868            0.9711
## 4                0.90          0.795            0.9801
## 5                0.95          0.704            0.9885
## 6                0.99          0.382            0.9971
```

# 7. How Many Measurements Are Needed?

The chosen method again, given only the first few principal components, worked out from the training beans.


``` r
components <- prcomp(features_of(train), center = TRUE, scale. = TRUE)
reduced <- function(part, k) {
  x <- predict(components, features_of(part))[, 1:k, drop = FALSE]
  data.frame(x, Class = part$Class)
}
do.call(rbind, lapply(c(2, 4, 6, 8, 16), function(k) {
  model <- MODELS[[best]]$fit(reduced(train, k), settings_of(best))
  data.frame(components = k, test_accuracy = round(accuracy(test$Class, model(reduced(test, k))), 4))
}))
```

```
##   components test_accuracy
## 1          2        0.8650
## 2          4        0.8909
## 3          6        0.9240
## 4          8        0.9270
## 5         16        0.9266
```

# 8. Save the Model

The chosen method is fitted on all the beans, with the settings found above.


``` r
final <- if (best == "Support vector machine") {
  fit_svm(d, settings_of(best), with_probability = TRUE)
} else MODELS[[best]]$fit(d, settings_of(best))
ranges <- sapply(as.data.frame(features_of(d)), range)
saveRDS(list(name = best, predict = final, ranges = ranges), "bean_model.rds")
cat("Saved:", best, "\n")
```

```
## Saved: Support vector machine
```

# 9. Limits

* All beans were photographed with one set-up. A different camera, distance or lighting would change the measurements, so the model would need retraining.
* Only these seven types exist to it. A stone, a broken bean or another variety would still be given one of the seven names.
* The data does not say which beans came from the same photograph or seed lot, so performance on a new lot may be lower.
* Colour is not among the measurements.

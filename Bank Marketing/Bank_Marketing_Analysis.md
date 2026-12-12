# Who Should the Bank Call?



# Goal

A Portuguese bank phoned clients to sell a term deposit. Most said no. **Before a call is made**, can the clients most likely to say yes be put at the top of the list, so a limited number of calls reaches more of them?

**Data:** Moro, S., Rita, P. and Cortez, P. (2014), *Bank Marketing*, UCI Machine Learning Repository, <https://doi.org/10.24432/C5K306>, licensed CC BY 4.0. 45,211 rows, one per client contacted, **in date order** from May 2008 to November 2010.

# 1. Load and Check


``` r
source("models.R")
d <- load_data()
n <- nrow(d)
str(d)
```

```
## 'data.frame':	45211 obs. of  17 variables:
##  $ age      : int  58 44 33 47 33 35 28 42 58 43 ...
##  $ job      : Factor w/ 12 levels "admin.","blue-collar",..: 5 10 3 2 12 5 5 3 6 10 ...
##  $ marital  : Factor w/ 3 levels "divorced","married",..: 2 3 2 2 3 2 3 1 2 3 ...
##  $ education: Factor w/ 4 levels "primary","secondary",..: 3 2 2 4 4 3 3 3 1 2 ...
##  $ default  : Factor w/ 2 levels "no","yes": 1 1 1 1 1 1 1 2 1 1 ...
##  $ balance  : int  2143 29 2 1506 1 231 447 2 121 593 ...
##  $ housing  : Factor w/ 2 levels "no","yes": 2 2 2 2 1 2 2 2 2 2 ...
##  $ loan     : Factor w/ 2 levels "no","yes": 1 1 2 1 1 1 2 1 1 1 ...
##  $ contact  : Factor w/ 3 levels "cellular","telephone",..: 3 3 3 3 3 3 3 3 3 3 ...
##  $ day      : int  5 5 5 5 5 5 5 5 5 5 ...
##  $ month    : Factor w/ 12 levels "apr","aug","dec",..: 9 9 9 9 9 9 9 9 9 9 ...
##  $ duration : int  261 151 76 92 198 139 217 380 50 55 ...
##  $ campaign : int  1 1 1 1 1 1 1 1 1 1 ...
##  $ pdays    : int  -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 ...
##  $ previous : int  0 0 0 0 0 0 0 0 0 0 ...
##  $ poutcome : Factor w/ 4 levels "failure","other",..: 4 4 4 4 4 4 4 4 4 4 ...
##  $ y        : int  0 0 0 0 0 0 0 0 0 0 ...
```

``` r
cat("Missing values:", sum(is.na(d)), "  duplicate rows:", sum(duplicated(d)), "\n")
```

```
## Missing values: 0   duplicate rows: 0
```

``` r
cat("Share who subscribed:", round(mean(d$y), 3), "\n")
```

```
## Share who subscribed: 0.117
```

Some fields use the word `unknown`, which is kept as its own category.

# 2. The Success Rate Changes Hugely Over Time


``` r
tenth <- ceiling(10 * seq_len(n) / n)
rate <- tapply(d$y, tenth, mean)
barplot(rate, names.arg = paste0(seq(0, 90, 10), "-", seq(10, 100, 10), "%"), col = "steelblue",
        las = 2, cex.names = 0.8, ylab = "Share who said yes",
        main = "Success rate, oldest rows to newest")
```

![plot of chunk drift](figures/fig-drift-1.png)

``` r
round(rate, 3)
```

```
##     1     2     3     4     5     6     7     8     9    10 
## 0.030 0.037 0.048 0.064 0.061 0.062 0.105 0.131 0.161 0.471
```

The newest clients say yes many times more often than the oldest. The mix of clients changed, and probably the economy and the way the bank chose whom to call.

This decides how the work has to be tested. **Shuffling the rows would let a model learn from the future.** So:

* **Newest 20%** of rows: the test set, used once, at the end.
* Model choice: train on the oldest 40%, check on the next 10%; then 50%, 60% and 70%.
* Settings inside each model are chosen on the newest part of its own training rows.


``` r
position <- seq_len(n) / n
periods <- list(
  validate_1 = list(train = position <= 0.4, test = position > 0.4 & position <= 0.5),
  validate_2 = list(train = position <= 0.5, test = position > 0.5 & position <= 0.6),
  validate_3 = list(train = position <= 0.6, test = position > 0.6 & position <= 0.7),
  validate_4 = list(train = position <= 0.7, test = position > 0.7 & position <= 0.8),
  final      = list(train = position <= 0.8, test = position > 0.8)
)
```

# 3. What Is Left Out: the Length of the Call

`duration`, the length of the call, is in the data and predicts very well, because people who agree stay on the phone. **It is not known before the call**, so it cannot help decide whom to call.


``` r
boxplot(duration ~ y, data = d, outline = FALSE, names = c("No", "Yes"),
        xlab = "Subscribed", ylab = "Call length (seconds)", col = "gray85")
```

![plot of chunk duration](figures/fig-duration-1.png)

# 4. Who Says Yes


``` r
rate_by <- function(x) {
  t <- data.frame(clients = as.vector(table(x)), share_yes = round(as.vector(tapply(d$y, x, mean)), 3),
                  row.names = names(table(x)))
  t[order(-t$share_yes), ]
}
rate_by(d$poutcome)
```

```
##         clients share_yes
## success    1511     0.647
## other      1840     0.167
## failure    4901     0.126
## unknown   36959     0.092
```

``` r
rate_by(d$job)
```

```
##               clients share_yes
## student           938     0.287
## retired          2264     0.228
## unemployed       1303     0.155
## management       9458     0.138
## admin.           5171     0.122
## self-employed    1579     0.118
## unknown           288     0.118
## technician       7597     0.111
## services         4154     0.089
## housemaid        1240     0.088
## entrepreneur     1487     0.083
## blue-collar      9732     0.073
```

``` r
rate_by(cut(d$age, c(17, 25, 35, 45, 55, 65, 100)))
```

```
##          clients share_yes
## (65,100]     751     0.426
## (17,25]     1336     0.240
## (55,65]     4149     0.141
## (25,35]    15571     0.120
## (35,45]    13856     0.094
## (45,55]     9548     0.094
```

These are averages over the whole period, so they mix in the changes over time.

# 5. Comparing the Models


``` r
library(parallel)

jobs <- expand.grid(model = names(MODELS), period = names(periods), stringsAsFactors = FALSE)

run_job <- function(j) {
  p <- periods[[jobs$period[j]]]
  predicted <- MODELS[[jobs$model[j]]](d[p$train, ])(d[p$test, ])
  list(model = jobs$model[j], period = jobs$period[j], predicted = predicted,
       auc = auc(d$y[p$test], predicted), top20 = found_in_top(d$y[p$test], predicted))
}

cl <- makeCluster(max(1, min(10, detectCores() - 2)))
here <- getwd()
clusterExport(cl, "here", envir = environment())
invisible(clusterEvalQ(cl, { setwd(here); source("models.R") }))
clusterExport(cl, c("d", "periods", "jobs"), envir = environment())
environment(run_job) <- globalenv()
runs <- parLapplyLB(cl, seq_len(nrow(jobs)), run_job)
stopCluster(cl)

scores <- do.call(rbind, lapply(runs, function(r) as.data.frame(r[c("model", "period", "auc", "top20")])))
```


``` r
validation <- scores[scores$period != "final", ]
final <- scores[scores$period == "final", ]
results <- data.frame(model = names(MODELS))
results$validation_auc <- as.vector(tapply(validation$auc, validation$model, mean)[results$model])
results$validation_top20 <- as.vector(tapply(validation$top20, validation$model, mean)[results$model])
results$test_auc <- final$auc[match(results$model, final$model)]
results$test_top20 <- final$top20[match(results$model, final$model)]
results <- results[order(-results$validation_auc), ]
results[, -1] <- round(results[, -1], 3)
print(results, row.names = FALSE)
```

```
##                   model validation_auc validation_top20 test_auc test_top20
##    XGBoost without date          0.586            0.306    0.708      0.342
##                 XGBoost          0.582            0.296    0.703      0.331
##     Logistic regression          0.563            0.267    0.681      0.360
##           Random forest          0.541            0.236    0.688      0.307
##           Decision tree          0.527            0.225    0.567      0.293
##  Previous success first          0.513            0.216    0.626      0.362
```

``` r
best <- results$model[1]
cat("Chosen on validation:", best, "\n")
```

```
## Chosen on validation: XGBoost without date
```

`auc` is the chance that a client who subscribes is ranked above one who does not: 0.5 is guessing, 1 is perfect. `top20` is the share of all subscribers found by calling only the best-ranked fifth of clients; calling at random would find 0.2.

The model is **chosen on the validation periods**. The test columns are only for reporting.

Two things to notice. **Scores are modest**: on the validation periods every method is only a little better than guessing. And **the simple rule is hard to beat**: in the test period, calling last campaign's successes first reaches as many subscribers in the top fifth as any model. The models rank the rest of the list better, which is why their `auc` is higher.


``` r
round(tapply(validation$auc, list(validation$model, validation$period), mean), 3)
```

```
##                        validate_1 validate_2 validate_3 validate_4
## Decision tree               0.500      0.500      0.500      0.608
## Logistic regression         0.516      0.445      0.605      0.687
## Previous success first      0.500      0.505      0.506      0.541
## Random forest               0.504      0.586      0.549      0.527
## XGBoost                     0.551      0.509      0.590      0.679
## XGBoost without date        0.565      0.495      0.598      0.686
```

## 5.1 Two Ways to Get a Flattering Result


``` r
random_auc <- function(fit) {
  set.seed(1)
  fold <- sample(rep(1:5, length.out = n))
  predicted <- numeric(n)
  for (k in 1:5) predicted[fold == k] <- fit(d[fold != k, ])(d[fold == k, ])
  auc(d$y, predicted)
}
test <- periods$final$test
with_duration <- fit_boost_with(c(FEATURES, "duration"))(d[periods$final$train, ],
                                                         data.frame(max_depth = 3, nrounds = 300))
data.frame(
  how = c("Honest: past predicts future", "Rows shuffled at random", "Call length included"),
  xgboost_auc = round(c(results$test_auc[results$model == "XGBoost"],
                        random_auc(function(train) fit_boost_with(FEATURES)(train, data.frame(max_depth = 3, nrounds = 300))),
                        auc(d$y[test], with_duration(d[test, ]))), 3)
)
```

```
##                            how xgboost_auc
## 1 Honest: past predicts future       0.703
## 2      Rows shuffled at random       0.794
## 3         Call length included       0.796
```

# 6. What the Chosen Model Is Worth


``` r
chosen <- runs[[which(jobs$model == best & jobs$period == "final")]]$predicted
actual <- d$y[test]
share <- seq(0.05, 1, by = 0.05)
found <- sapply(share, function(s) found_in_top(actual, chosen, s))

plot(c(0, share), c(0, found), type = "l", lwd = 2, col = "steelblue",
     xlab = "Share of clients called (best first)", ylab = "Share of subscribers reached",
     main = "Test period")
abline(0, 1, lty = 2, col = "gray")
legend("bottomright", c(best, "Calling at random"), col = c("steelblue", "gray"), lty = 1:2)
```

![plot of chunk gains](figures/fig-gains-1.png)

``` r
top <- c(0.1, 0.2, 0.3, 0.5, 1)
data.frame(share_called = top,
           subscribers_reached = round(sapply(top, function(s) found_in_top(actual, chosen, s)), 3),
           yes_per_call = round(sapply(top, function(s) found_in_top(actual, chosen, s) * mean(actual) / s), 3))
```

```
##   share_called subscribers_reached yes_per_call
## 1          0.1               0.177        0.558
## 2          0.2               0.342        0.540
## 3          0.3               0.502        0.529
## 4          0.5               0.709        0.448
## 5          1.0               1.000        0.316
```

## 6.1 The Probabilities Cannot Be Trusted, Only the Order


``` r
band <- cut(rank(chosen, ties.method = "first"), 5, labels = c("lowest fifth", "2nd", "3rd", "4th", "highest fifth"))
data.frame(predicted = round(as.vector(tapply(chosen, band, mean)), 3),
           actual = round(as.vector(tapply(actual, band, mean)), 3),
           row.names = levels(band))
```

```
##               predicted actual
## lowest fifth      0.047  0.123
## 2nd               0.067  0.193
## 3rd               0.092  0.291
## 4th               0.158  0.432
## highest fifth     0.401  0.540
```

The model learned from a time when far fewer people said yes, so its percentages are much too low for the test period. **Use it to rank clients, not to say how likely each one is.**

## 6.2 Does Calling Fewer People Pay?

This needs figures the data does not give. **Assume** a call costs 1 unit and a subscription is worth 10.


``` r
profit <- function(s) 10 * found_in_top(actual, chosen, s) * sum(actual) - 1 * round(s * length(actual))
worth <- data.frame(share_called = top,
                    profit = round(sapply(top, profit)),
                    profit_per_call = round(sapply(top, function(s) profit(s) / round(s * length(actual))), 2))
worth
```

```
##   share_called profit profit_per_call
## 1          0.1   4146            4.59
## 2          0.2   7961            4.40
## 3          0.3  11627            4.29
## 4          0.5  15718            3.48
## 5          1.0  19517            2.16
```

With these assumed figures a call pays for itself if more than 1 in 10 say yes. In the test period even the lowest-ranked fifth did, so **calling everyone earns the most in total**. Ranking matters when calls are limited, or cost more relative to a sale: the best-ranked calls earn about twice as much each as the average call.

# 7. What the Model Relies On


``` r
model <- MODELS[[best]](d[periods$final$train, ])
test_rows <- d[test, ]
base <- auc(actual, model(test_rows))
used <- if (grepl("without date", best)) setdiff(FEATURES, CALENDAR) else FEATURES
set.seed(7)
drop_in_auc <- sapply(used, function(f) {
  mean(replicate(5, {
    shuffled <- test_rows
    shuffled[[f]] <- sample(shuffled[[f]])
    base - auc(actual, model(shuffled))
  }))
})
par(mar = c(4, 7, 3, 1))
barplot(tail(sort(drop_in_auc), 10), horiz = TRUE, las = 1, col = "steelblue",
        xlab = "Fall in AUC when shuffled", main = "Most used information")
```

![plot of chunk importance](figures/fig-importance-1.png)

``` r
round(sort(drop_in_auc, decreasing = TRUE), 3)
```

```
##  poutcome       age   balance   housing   contact  campaign education     pdays 
##     0.103     0.021     0.017     0.017     0.007     0.006     0.004     0.004 
##      loan       job   marital   default  previous 
##     0.001     0.001     0.000     0.000    -0.003
```

This shows what the model uses, not what makes people say yes.

# 8. Save the Model

The chosen method is fitted on all rows, so that it includes the most recent period.


``` r
saved <- list(name = best, predict = MODELS[[best]](d), levels = lapply(Filter(is.factor, d), levels))
saveRDS(saved, "bank_model.rds")
cat("Saved:", best, "\n")
```

```
## Saved: XGBoost without date
```

# 9. Limits

* One bank, one product, 2008 to 2010, which includes a financial crisis. It will not carry over to today.
* The data only covers people the bank chose to call.
* `campaign` counts the calls in the current campaign, so it is only known as the calls happen.
* Age and marital status are inputs. A real system would need a fairness review.
* A model like this needs to be checked and retrained often, because success rates move.

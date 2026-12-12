# Taxifare Prediction



# 1. Load Data


``` r
df <- read.csv("TaxiFare.csv")
str(df)
```

```
## 'data.frame':	50000 obs. of  8 variables:
##  $ unique_id           : chr  "26:21.0" "52:16.0" "35:00.0" "30:42.0" ...
##  $ amount              : num  4.5 16.9 5.7 7.7 5.3 12.1 7.5 16.5 9 8.9 ...
##  $ date_time_of_pickup : chr  "2009-06-15 17:26:21 UTC" "2010-01-05 16:52:16 UTC" "2011-08-18 00:35:00 UTC" "2012-04-21 04:30:42 UTC" ...
##  $ longitude_of_pickup : num  -73.8 -74 -74 -74 -74 ...
##  $ latitude_of_pickup  : num  40.7 40.7 40.8 40.7 40.8 ...
##  $ longitude_of_dropoff: num  -73.8 -74 -74 -74 -74 ...
##  $ latitude_of_dropoff : num  40.7 40.8 40.8 40.8 40.8 ...
##  $ no_of_passenger     : int  1 1 2 1 1 1 1 1 1 2 ...
```

# 2. Structure & Summary


``` r
summary(df)
```

```
##   unique_id             amount       date_time_of_pickup longitude_of_pickup
##  Length:50000       Min.   : -5.00   Length:50000        Min.   :-75.42     
##  Class :character   1st Qu.:  6.00   Class :character    1st Qu.:-73.99     
##  Mode  :character   Median :  8.50   Mode  :character    Median :-73.98     
##                     Mean   : 11.36                       Mean   :-72.51     
##                     3rd Qu.: 12.50                       3rd Qu.:-73.97     
##                     Max.   :200.00                       Max.   : 40.78     
##  latitude_of_pickup longitude_of_dropoff latitude_of_dropoff no_of_passenger
##  Min.   :-74.01     Min.   :-84.65       Min.   :-74.01      Min.   :0.000  
##  1st Qu.: 40.73     1st Qu.:-73.99       1st Qu.: 40.73      1st Qu.:1.000  
##  Median : 40.75     Median :-73.98       Median : 40.75      Median :1.000  
##  Mean   : 39.93     Mean   :-72.50       Mean   : 39.93      Mean   :1.668  
##  3rd Qu.: 40.77     3rd Qu.:-73.96       3rd Qu.: 40.77      3rd Qu.:2.000  
##  Max.   :401.08     Max.   : 40.85       Max.   : 43.42      Max.   :6.000
```

# 3. Missing Values


``` r
colSums(is.na(df))
```

```
##            unique_id               amount  date_time_of_pickup 
##                    0                    0                    0 
##  longitude_of_pickup   latitude_of_pickup longitude_of_dropoff 
##                    0                    0                    0 
##  latitude_of_dropoff      no_of_passenger 
##                    0                    0
```

No missing values — good. But `summary()` above flags several **data quality problems** we'll need to fix before modeling:

- `amount`: minimum is **-5.00** (a fare can't be negative)
- `longitude_of_pickup` / `longitude_of_dropoff`: max is around **40.78**, but valid NYC longitudes are near **-74** — some rows have swapped or corrupted coordinates
- `latitude_of_dropoff`: max is **401.08**, way outside any valid latitude (-90 to 90)
- `no_of_passenger`: minimum is **0** — a trip with 0 passengers doesn't make sense

# 4. Target Variable: `amount`


``` r
hist(df$amount,
     breaks = 100,
     main = "Fare Amount Distribution",
     xlab = "Amount")
```

![plot of chunk target-dist](figures/fig-target-dist-1.png)

``` r
summary(df$amount)
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
##   -5.00    6.00    8.50   11.36   12.50  200.00
```

# 5. Passenger Count


``` r
table(df$no_of_passenger)
```

```
## 
##     0     1     2     3     4     5     6 
##   165 34808  7386  2183  1016  3453   989
```

# 6. Data Cleaning

Based on the issues found in section 3, we filter down to plausible NYC trips:


``` r
# NYC bounding box (roughly) - drop rows outside it
nyc_bounds <- list(lon = c(-74.3, -73.7), lat = c(40.5, 40.9))

lon_ok_pickup  <- df$longitude_of_pickup  >= nyc_bounds$lon[1] &
  df$longitude_of_pickup  <= nyc_bounds$lon[2]
lon_ok_dropoff <- df$longitude_of_dropoff >= nyc_bounds$lon[1] &
  df$longitude_of_dropoff <= nyc_bounds$lon[2]
lat_ok_pickup  <- df$latitude_of_pickup   >= nyc_bounds$lat[1] &
  df$latitude_of_pickup   <= nyc_bounds$lat[2]
lat_ok_dropoff <- df$latitude_of_dropoff  >= nyc_bounds$lat[1] &
  df$latitude_of_dropoff  <= nyc_bounds$lat[2]

df_clean <- subset(
  df,
  amount > 0 &
    no_of_passenger >= 1 & no_of_passenger <= 6 &
    lon_ok_pickup & lon_ok_dropoff & lat_ok_pickup & lat_ok_dropoff
)

cat("Rows before cleaning:", nrow(df), "\n")
```

```
## Rows before cleaning: 50000
```

``` r
cat("Rows after cleaning: ", nrow(df_clean), "\n")
```

```
## Rows after cleaning:  48697
```

``` r
summary(df_clean$amount)
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
##    0.01    6.00    8.50   11.31   12.50  165.00
```

# 7. Feature Engineering

## 7.1 Trip Distance (Haversine)

Straight-line distance between pickup and dropoff is usually the single strongest predictor of fare, so we compute it in kilometers.


``` r
haversine_km <- function(lon1, lat1, lon2, lat2) {
  r <- 6371 # Earth radius in km
  to_rad <- function(deg) deg * pi / 180

  dlat <- to_rad(lat2 - lat1)
  dlon <- to_rad(lon2 - lon1)

  a <- sin(dlat / 2)^2 +
    cos(to_rad(lat1)) * cos(to_rad(lat2)) * sin(dlon / 2)^2
  c <- 2 * asin(pmin(1, sqrt(a)))

  r * c
}

df_clean$distance_km <- haversine_km(
  df_clean$longitude_of_pickup, df_clean$latitude_of_pickup,
  df_clean$longitude_of_dropoff, df_clean$latitude_of_dropoff
)

summary(df_clean$distance_km)
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
##   0.000   1.263   2.158   3.317   3.929  33.844
```

``` r
hist(df_clean$distance_km,
     breaks = 100,
     main = "Trip Distance Distribution",
     xlab = "Distance (km)")
```

![plot of chunk distance](figures/fig-distance-1.png)

Some trips will have 0 km distance (pickup = dropoff) — worth a quick check before deciding whether to drop them:


``` r
sum(df_clean$distance_km == 0)
```

```
## [1] 518
```

## 7.2 Datetime Features

`date_time_of_pickup` is a string: parse it and pull out the hour, day of week, month and year, since fares vary with all of these.

The timestamps are in **UTC**, so they are converted to **New York time**. Without this the hour is four or five hours out, and late-evening trips land on the wrong day.


``` r
pickup <- as.POSIXct(df_clean$date_time_of_pickup, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
in_new_york <- function(part) format(pickup, part, tz = "America/New_York")

df_clean$pickup_hour  <- as.integer(in_new_york("%H"))
df_clean$pickup_wday  <- in_new_york("%A")
df_clean$pickup_month <- as.integer(in_new_york("%m"))
df_clean$pickup_year  <- as.integer(in_new_york("%Y"))

table(df_clean$pickup_hour)
```

```
## 
##    0    1    2    3    4    5    6    7    8    9   10   11   12   13   14   15 
##  561  660 1269 1988 2207 2282 2273 2313 2441 2407 2413 2146 2109 2687 2977 2914 
##   16   17   18   19   20   21   22   23 
## 2792 2743 2541 2248 1679 1326  977  744
```

``` r
table(df_clean$pickup_wday)
```

```
## 
##    Friday    Monday  Saturday    Sunday  Thursday   Tuesday Wednesday 
##      8041      6417      7547      5301      7470      6844      7077
```

``` r
table(df_clean$pickup_year)
```

```
## 
## 2008 2009 2010 2011 2012 2013 2014 2015 
##    6 7589 7426 7511 7743 7659 7387 3376
```

## 7.3 Sanity Check: Fare vs. Distance


``` r
plot(df_clean$distance_km, df_clean$amount,
     xlim = c(0, 50), ylim = c(0, 100),
     main = "Fare vs. Distance", xlab = "Distance (km)", ylab = "Fare ($)",
     pch = ".")
```

![plot of chunk fare-vs-distance](figures/fig-fare-vs-distance-1.png)

The flat horizontal lines on trips of about 20 km are most likely fixed airport fares, which distance alone cannot explain.

Trips with 0 km distance are likely data errors or cancelled rides, so they are dropped.


``` r
df_clean <- subset(df_clean, distance_km > 0)
nrow(df_clean)
```

```
## [1] 48179
```

# 8. Train/Test Split & Baseline Model

## 8.1 Prepare Modeling Data

Convert `pickup_wday` to a factor and select the columns we'll actually model with.


``` r
df_model <- df_clean
df_model$pickup_wday <- factor(df_model$pickup_wday)

model_cols <- c(
  "amount", "distance_km", "no_of_passenger",
  "pickup_hour", "pickup_wday", "pickup_month", "pickup_year"
)
df_model <- df_model[, model_cols]
str(df_model)
```

```
## 'data.frame':	48179 obs. of  7 variables:
##  $ amount         : num  4.5 16.9 5.7 7.7 5.3 12.1 7.5 16.5 9 8.9 ...
##  $ distance_km    : num  1.03 8.45 1.39 2.8 2 ...
##  $ no_of_passenger: int  1 1 2 1 1 1 1 1 1 2 ...
##  $ pickup_hour    : int  13 11 20 0 2 4 15 12 8 21 ...
##  $ pickup_wday    : Factor w/ 7 levels "Friday","Monday",..: 2 6 7 3 6 5 6 7 2 6 ...
##  $ pickup_month   : int  6 1 8 4 3 1 11 1 12 9 ...
##  $ pickup_year    : int  2009 2010 2011 2012 2010 2011 2012 2012 2012 2009 ...
```

## 8.2 Train/Test Split (80/20)


``` r
set.seed(42)
n <- nrow(df_model)
train_idx <- sample(seq_len(n), size = 0.8 * n)

train <- df_model[train_idx, ]
test  <- df_model[-train_idx, ]

cat("Train rows:", nrow(train), "\n")
```

```
## Train rows: 38543
```

``` r
cat("Test rows: ", nrow(test), "\n")
```

```
## Test rows:  9636
```

## 8.3 Baseline: Linear Regression


``` r
lm_fit <- lm(amount ~ ., data = train)
summary(lm_fit)
```

```
## 
## Call:
## lm(formula = amount ~ ., data = train)
## 
## Residuals:
##     Min      1Q  Median      3Q     Max 
## -45.591  -1.706  -0.490   0.907 148.907 
## 
## Coefficients:
##                        Estimate Std. Error t value Pr(>|t|)    
## (Intercept)          -1.083e+03  2.383e+01 -45.462  < 2e-16 ***
## distance_km           2.311e+00  6.192e-03 373.168  < 2e-16 ***
## no_of_passenger       3.965e-02  1.702e-02   2.329   0.0198 *  
## pickup_hour          -5.350e-02  3.786e-03 -14.133  < 2e-16 ***
## pickup_wdayMonday    -3.837e-01  8.112e-02  -4.730 2.25e-06 ***
## pickup_wdaySaturday  -3.086e-01  7.768e-02  -3.972 7.14e-05 ***
## pickup_wdaySunday    -6.665e-01  8.599e-02  -7.750 9.40e-15 ***
## pickup_wdayThursday   1.404e-01  7.794e-02   1.801   0.0717 .  
## pickup_wdayTuesday   -1.004e-01  7.988e-02  -1.257   0.2087    
## pickup_wdayWednesday -2.484e-03  7.910e-02  -0.031   0.9750    
## pickup_month          8.605e-02  6.381e-03  13.484  < 2e-16 ***
## pickup_year           5.404e-01  1.184e-02  45.628  < 2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 4.312 on 38531 degrees of freedom
## Multiple R-squared:  0.7876,	Adjusted R-squared:  0.7876 
## F-statistic: 1.299e+04 on 11 and 38531 DF,  p-value: < 2.2e-16
```

## 8.4 Evaluate on Test Set


``` r
preds <- predict(lm_fit, newdata = test)

rmse <- sqrt(mean((test$amount - preds)^2))
mae  <- mean(abs(test$amount - preds))

cat("RMSE:", round(rmse, 3), "\n")
```

```
## RMSE: 4.35
```

``` r
cat("MAE: ", round(mae, 3), "\n")
```

```
## MAE:  2.257
```

# 9. Random Forest

Random forest can capture non-linear effects (e.g. short vs. long trips having different $/km rates) that linear regression misses.


``` r
library(randomForest)
```

```
## randomForest 4.7-1.2
```

```
## Type rfNews() to see new features/changes/bug fixes.
```

``` r
set.seed(42)
rf_fit <- randomForest(
  amount ~ .,
  data = train,
  ntree = 100,
  importance = TRUE
)

rf_fit
```

```
## 
## Call:
##  randomForest(formula = amount ~ ., data = train, ntree = 100,      importance = TRUE) 
##                Type of random forest: regression
##                      Number of trees: 100
## No. of variables tried at each split: 2
## 
##           Mean of squared residuals: 16.48285
##                     % Var explained: 81.17
```

## 9.1 Evaluate on Test Set


``` r
rf_preds <- predict(rf_fit, newdata = test)

rf_rmse <- sqrt(mean((test$amount - rf_preds)^2))
rf_mae  <- mean(abs(test$amount - rf_preds))

cat("RF RMSE:", round(rf_rmse, 3), "\n")
```

```
## RF RMSE: 3.968
```

``` r
cat("RF MAE: ", round(rf_mae, 3), "\n")
```

```
## RF MAE:  2.1
```

## 9.2 Feature Importance


``` r
importance(rf_fit)
```

```
##                    %IncMSE IncNodePurity
## distance_km     196.226414    2781003.98
## no_of_passenger   4.477053      31695.05
## pickup_hour      12.797266     121245.25
## pickup_wday       2.033853      69155.54
## pickup_month      2.625265      72413.04
## pickup_year      26.263013      98271.35
```

``` r
varImpPlot(rf_fit, main = "Random Forest Feature Importance")
```

![plot of chunk rf-importance](figures/fig-rf-importance-1.png)

# 10. XGBoost

Random forest averages many independently-built trees. XGBoost instead builds trees sequentially, where each new tree focuses on correcting the errors of the previous ones — this often does a little better on tabular data, though here it and random forest come out close.

## 10.1 Prepare Matrix Data

XGBoost needs a numeric matrix, so `model.matrix()` turns `pickup_wday` into 0/1 columns.

It stops adding trees when the error on a **validation set** stops improving. That set is taken out of the training rows, so the test rows play no part in any training decision.


``` r
library(xgboost)
```

```
## Warning: package 'xgboost' was built under R version 4.4.3
```

``` r
train_matrix <- model.matrix(amount ~ . - 1, data = train)
test_matrix  <- model.matrix(amount ~ . - 1, data = test)

set.seed(42)
val_idx <- sample(nrow(train_matrix), size = 0.15 * nrow(train_matrix))

dfit <- xgb.DMatrix(train_matrix[-val_idx, ], label = train$amount[-val_idx])
dval <- xgb.DMatrix(train_matrix[val_idx, ], label = train$amount[val_idx])
```

## 10.2 Train


``` r
xgb_params <- list(objective = "reg:squarederror", max_depth = 6, learning_rate = 0.1, eval_metric = "rmse")

set.seed(42)
xgb_fit <- xgb.train(
  params = xgb_params, data = dfit, nrounds = 500,
  evals = list(validation = dval), early_stopping_rounds = 15, print_every_n = 25
)
```

```
## Will train until validation_rmse hasn't improved in 15 rounds.
## 
## [1]	validation-rmse:8.684585 
## [26]	validation-rmse:4.040255 
## [51]	validation-rmse:4.019838 
## Stopping. Best iteration:
## [54]	validation-rmse:4.032855
## 
## [54]	validation-rmse:4.032855
```

``` r
best_rounds <- attributes(xgb_fit)$early_stop$best_iteration
cat("Trees used:", best_rounds, "\n")
```

```
## Trees used: 39
```

## 10.3 Evaluate on Test Set


``` r
xgb_preds <- predict(xgb_fit, test_matrix)

xgb_rmse <- sqrt(mean((test$amount - xgb_preds)^2))
xgb_mae  <- mean(abs(test$amount - xgb_preds))

cat("XGB RMSE:", round(xgb_rmse, 3), "\n")
```

```
## XGB RMSE: 4.083
```

``` r
cat("XGB MAE: ", round(xgb_mae, 3), "\n")
```

```
## XGB MAE:  2.056
```

## 10.4 Feature Importance


``` r
xgb_importance <- xgb.importance(model = xgb_fit)
xgb_importance
```

```
##                  Feature         Gain       Cover  Frequency
##                   <char>        <num>       <num>      <num>
##  1:          distance_km 0.9273851639 0.559008413 0.27938050
##  2:          pickup_year 0.0279460356 0.109336251 0.12541755
##  3:          pickup_hour 0.0178091338 0.141537877 0.25083510
##  4:         pickup_month 0.0074807755 0.074529396 0.14485272
##  5:      no_of_passenger 0.0073017469 0.023375223 0.05435773
##  6:  pickup_wdayThursday 0.0052625942 0.010609162 0.02247191
##  7:    pickup_wdayFriday 0.0018702446 0.003920238 0.01822047
##  8:    pickup_wdaySunday 0.0015190568 0.033170586 0.03370787
##  9:  pickup_wdaySaturday 0.0013831904 0.013133604 0.02156089
## 10: pickup_wdayWednesday 0.0006875621 0.007301464 0.01488005
## 11:   pickup_wdayTuesday 0.0006856164 0.003262827 0.01791679
## 12:    pickup_wdayMonday 0.0006688799 0.020814959 0.01639842
```

``` r
xgb.plot.importance(xgb_importance, main = "XGBoost Feature Importance")
```

![plot of chunk xgb-importance](figures/fig-xgb-importance-1.png)

# 11. Model Comparison


``` r
r_squared <- function(p) 1 - sum((test$amount - p)^2) / sum((test$amount - mean(test$amount))^2)

results <- data.frame(
  model = c("Linear Regression", "Random Forest", "XGBoost"),
  RMSE  = c(rmse, rf_rmse, xgb_rmse),
  MAE   = c(mae, rf_mae, xgb_mae),
  R2    = c(r_squared(preds), r_squared(rf_preds), r_squared(xgb_preds))
)
results
```

```
##               model     RMSE      MAE        R2
## 1 Linear Regression 4.350176 2.257147 0.7821372
## 2     Random Forest 3.967623 2.099954 0.8187699
## 3           XGBoost 4.082505 2.055822 0.8081230
```

**Is the ranking just luck of one split?** The same comparison on five different splits of all the cleaned rows. The folds run in parallel to save time.


``` r
library(parallel)

set.seed(42)
fold <- sample(rep(1:5, length.out = nrow(df_model)))

score_fold <- function(k) {
  library(randomForest); library(xgboost)
  tr <- df_model[fold != k, ]; te <- df_model[fold == k, ]
  score <- function(p) c(RMSE = sqrt(mean((te$amount - p)^2)), MAE = mean(abs(te$amount - p)))

  set.seed(42)
  linear <- predict(lm(amount ~ ., data = tr), te)
  forest <- predict(randomForest(amount ~ ., data = tr, ntree = 100), te)
  booster <- xgb.train(params = c(xgb_params, nthread = 2),
                       data = xgb.DMatrix(model.matrix(amount ~ . - 1, tr), label = tr$amount), nrounds = best_rounds)
  boosted <- predict(booster, model.matrix(amount ~ . - 1, te))

  rbind("Linear Regression" = score(linear), "Random Forest" = score(forest), "XGBoost" = score(boosted))
}

cl <- makeCluster(min(5, detectCores() - 1))
environment(score_fold) <- globalenv()   # send the workers only what is listed here
clusterExport(cl, c("df_model", "fold", "xgb_params", "best_rounds"), envir = environment())
scores <- parLapply(cl, 1:5, score_fold)
stopCluster(cl)

round(Reduce(`+`, scores) / length(scores), 3)
```

```
##                    RMSE   MAE
## Linear Regression 4.307 2.228
## Random Forest     4.005 2.094
## XGBoost           4.001 2.036
```

# 12. Save the Best Model

Saves the XGBoost model and the column order it expects.


``` r
xgb.save(xgb_fit, "xgb_model.json")
```

```
## [1] TRUE
```

``` r
saveRDS(colnames(train_matrix), "feature_columns.rds")

cat("Model and column order saved.\n")
```

```
## Model and column order saved.
```

To reload later without retraining:


``` r
xgb_fit <- xgb.load("xgb_model.json")
columns <- readRDS("feature_columns.rds")
```

# How Many Bikes Will Be Rented Next Week?



# Goal

Forecast a bike-share system's **daily rentals for the coming week**, and find the **unusual days** in its history.

**Data:** Fanaee-T, H. (2013), *Bike Sharing*, UCI Machine Learning Repository, <https://doi.org/10.24432/C5W894>, licensed CC BY 4.0: daily totals of Capital Bikeshare in Washington D.C. for 2011 and 2012, with weather. Fanaee-T, H. and Gama, J. (2013), *Progress in Artificial Intelligence*.

# 1. Load and Check


``` r
source("models.R")
raw <- read.csv("day.csv")
d <- load_days()
cat("Days:", nrow(d), " from", format(min(d$date)), "to", format(max(d$date)), " missing days:", sum(diff(d$date) != 1), "\n")
```

```
## Days: 731  from 2011-01-01 to 2012-12-31  missing days: 0
```

``` r
cat("casual + registered = total on every day:", all(d$casual + d$registered == d$cnt), "\n")
```

```
## casual + registered = total on every day: TRUE
```

``` r
cat("Days with zero humidity (a fault, replaced by the median):", format(as.Date(raw$dteday[raw$hum == 0])), "\n")
```

```
## Days with zero humidity (a fault, replaced by the median): 2011-03-10
```

``` r
cat("Days where 'feels like' is far from the temperature (not used):", format(as.Date(raw$dteday[abs(raw$temp - raw$atemp) > 0.2])), "\n")
```

```
## Days where 'feels like' is far from the temperature (not used): 2012-08-17
```

`casual` and `registered` add up to the total, so they cannot be used to predict it.

# 2. The Shape of the Data


``` r
par(mar = c(3, 4, 3, 1))
plot(d$date, d$cnt, type = "l", col = "steelblue", xlab = "", ylab = "Rentals", main = "Daily rentals")
lines(d$date, stats::filter(d$cnt, rep(1 / 28, 28), sides = 2), lwd = 2)
```

![plot of chunk history](figures/fig-history-1.png)


``` r
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
boxplot(cnt ~ mnth, data = d, xlab = "Month", ylab = "Rentals", main = "Season", col = "gray85")
boxplot(cnt ~ weekday, data = d, names = c("Su", "Mo", "Tu", "We", "Th", "Fr", "Sa"), xlab = "", ylab = "Rentals", las = 2,
        main = "Weekday", col = "gray85")
```

![plot of chunk patterns](figures/fig-patterns-1.png)

``` r
round(tapply(d$cnt, format(d$date, "%Y"), mean))
```

```
## 2011 2012 
## 3406 5600
```

The service grew strongly from one year to the next, and there is a strong yearly cycle.

# 3. How the Forecasts Are Tested

A forecast may only use what had happened by the day it was made. So the test walks forward through time:

* every week, fit on **all days so far** and forecast the **next 7 days**;
* **January to June 2012** is used to choose the method;
* **July to December 2012** is the test, used to report.

Two methods are also run with the weather each day actually had. Nobody knows that a week ahead, so they are **not forecasts**: they show what a perfect weather forecast could add.


``` r
library(parallel)

first_2012 <- which(d$date == as.Date("2012-01-01")) - 1
origins <- seq(first_2012, nrow(d) - 1, by = 7)
all_methods <- c(METHODS, WITH_WEATHER)
jobs <- expand.grid(method = names(all_methods), origin = origins, stringsAsFactors = FALSE)

run_job <- function(j) {
  origin <- jobs$origin[j]
  predicted <- week_after(all_methods[[jobs$method[j]]], d, origin)
  rows <- origin + seq_along(predicted)
  data.frame(method = jobs$method[j], date = d$date[rows], actual = d$cnt[rows], predicted = predicted)
}

cl <- makeCluster(max(1, min(10, detectCores() - 2)))
here <- getwd()
clusterExport(cl, "here", envir = environment())
invisible(clusterEvalQ(cl, { setwd(here); source("models.R"); all_methods <- c(METHODS, WITH_WEATHER) }))
clusterExport(cl, c("d", "jobs"), envir = environment())
environment(run_job) <- globalenv()
runs <- do.call(rbind, parLapplyLB(cl, seq_len(nrow(jobs)), run_job))
stopCluster(cl)

runs$period <- ifelse(runs$date < as.Date("2012-07-01"), "choose", "test")
cat("Forecasts per method:", nrow(runs) / length(all_methods), "\n")
```

```
## Forecasts per method: 366
```

# 4. Results


``` r
score <- function(method, period) {
  r <- runs[runs$method == method & runs$period == period, ]
  error <- r$actual - r$predicted
  c(MAE = mean(abs(error)), typical_pct = 100 * median(abs(error) / r$actual), bias = mean(r$predicted - r$actual))
}
table_of <- function(names_in) {
  t <- data.frame(method = names_in,
                  t(sapply(names_in, score, period = "choose")),
                  t(sapply(names_in, score, period = "test")), row.names = NULL)
  names(t) <- c("method", "choose_MAE", "choose_pct", "choose_bias", "test_MAE", "test_pct", "test_bias")
  t[order(t$choose_MAE), ]
}
results <- table_of(names(METHODS))
print(format(results, digits = 3), row.names = FALSE)
```

```
##                   method choose_MAE choose_pct choose_bias test_MAE test_pct
##                    ARIMA        852       13.4      -106.0      923     9.30
##    Exponential smoothing        853       13.0        11.9      946     9.46
##            Random forest        859       13.1        33.0      966    11.97
##                  XGBoost        871       12.3       122.7      877     9.37
##         Ridge regression        901       14.3      -203.9     1028    12.10
##  Average of last 4 weeks        946       15.7      -398.7      970     9.62
##       Same day last week       1091       16.8      -181.5     1130    12.02
##  test_bias
##      334.1
##      419.8
##      -13.3
##      236.3
##     -181.3
##      329.5
##      184.5
```

``` r
best <- results$method[1]
cat("Chosen on January-June:", best, "\n")
```

```
## Chosen on January-June: ARIMA
```

`MAE` is the average miss in rentals; `pct` is the typical (median) miss as a share of the day's rentals; `bias` above zero means forecasts run high.

**The best methods are level.** ARIMA, exponential smoothing and random forest are within 1% of each other in the choosing period, so picking ARIMA is close to a coin toss. In the test period XGBoost happened to do best. The sophisticated methods beat the four-week average by about 10% in the choosing period and 5% in the test.


``` r
print(format(table_of(names(WITH_WEATHER)), digits = 3), row.names = FALSE)
```

```
##                        method choose_MAE choose_pct choose_bias test_MAE
##        XGBoost, weather known        620       8.43        44.1      649
##  Random forest, weather known        650       9.65       155.4      675
##  test_pct test_bias
##      7.01       147
##      7.78       106
```

**Weather is the main thing missing.** Told the actual weather, XGBoost's test error falls to 649, about 30% below ARIMA's 923. A real weather forecast is imperfect, so the true gain would be smaller.


``` r
chosen <- runs[runs$method == best & runs$period == "test", ]
par(mar = c(3, 4, 3, 1))
plot(chosen$date, chosen$actual, type = "l", col = "gray40", xlab = "", ylab = "Rentals",
     main = paste("Test period:", best))
lines(chosen$date, chosen$predicted, col = "steelblue", lwd = 2)
legend("bottomleft", c("actual", "forecast a week or less ahead"), col = c("gray40", "steelblue"), lwd = c(1, 2), cex = 0.8)
```

![plot of chunk forecast-plot](figures/fig-forecast-plot-1.png)

## 4.1 How Wide Should the Range Be?

The range comes from how wrong the chosen method was in the choosing period, and is then checked on the test period.


``` r
past <- runs[runs$method == best & runs$period == "choose", ]
band <- quantile(past$actual / past$predicted, c(0.1, 0.9))
inside <- chosen$actual >= chosen$predicted * band[1] & chosen$actual <= chosen$predicted * band[2]
cat("80% range: from", round(band[1], 2), "to", round(band[2], 2), "times the forecast\n")
```

```
## 80% range: from 0.78 to 1.33 times the forecast
```

``` r
cat("Share of test days inside it:", round(mean(inside), 3), "\n")
```

```
## Share of test days inside it: 0.842
```

``` r
saveRDS(list(method = best, band = as.numeric(band)), "forecast_settings.rds")
```

The range is wide: a forecast of 4,000 rentals means roughly 3,100 to 5,300. It covered 84% of test days, close to the 80% intended.

# 5. Unusual Days

Here the question is different: not "what will happen" but **"which days were not what the season, weekday, holiday and weather would suggest?"** All of the data, including that day's weather, may be used.

A regression of the logarithm of rentals is fitted in a way that pays little attention to extreme days (`rlm`), and days far from it are flagged.


``` r
library(MASS)
library(splines)

about <- data.frame(y = log(d$cnt), day = seq_len(nrow(d)), calendar(d$date, d$holiday),
                    d[, c("temp", "hum", "windspeed")], sky = factor(d$weathersit))
about$weekday <- factor(about$weekday)
unusual <- function(formula) {
  model <- rlm(formula, data = about, maxit = 100)
  miss <- about$y - fitted(model)
  list(score = (miss - median(miss)) / mad(miss), expected = exp(fitted(model)))
}
base <- y ~ ns(day, 6) + weekday + holiday + season_sin + season_cos + season_sin2 + season_cos2
plain <- unusual(base)
weather <- unusual(update(base, . ~ . + temp + I(temp^2) + hum + windspeed + sky))

flagged <- which(abs(weather$score) > 3.5)
list_days <- function(rows) data.frame(date = format(d$date[rows]), weekday = format(d$date[rows], "%a"),
                                       rentals = d$cnt[rows], expected = round(weather$expected[rows]),
                                       score = round(weather$score[rows], 1), holiday = d$holiday[rows],
                                       sky = d$weathersit[rows])
cat("Days flagged:", length(flagged), "of", nrow(d), " (low:", sum(weather$score[flagged] < 0), " high:", sum(weather$score[flagged] > 0), ")\n")
```

```
## Days flagged: 52 of 731  (low: 44  high: 8 )
```

``` r
print(list_days(flagged[order(weather$score[flagged])]), row.names = FALSE)
```

```
##        date weekday rentals expected score holiday sky
##  2012-10-29     Mon      22     2341 -42.0       0   3
##  2012-10-30     Tue    1096     4374 -12.4       0   2
##  2011-12-25     Sun     754     2878 -12.0       0   1
##  2012-12-24     Mon     920     3411 -11.8       0   2
##  2012-12-25     Tue    1013     3520 -11.2       1   2
##  2012-12-26     Wed     441     1521 -11.1       0   3
##  2011-12-24     Sat    1011     3456 -11.1       0   1
##  2011-01-27     Thu     431     1365 -10.4       0   1
##  2011-08-27     Sat    1115     3460 -10.2       0   2
##  2011-03-06     Sun     605     1672  -9.1       0   2
##  2012-12-29     Sat    1341     3666  -9.0       0   2
##  2011-12-27     Tue    1162     2997  -8.5       0   2
##  2011-11-24     Thu    1495     3739  -8.2       1   1
##  2011-12-26     Mon    1317     3077  -7.6       1   1
##  2012-12-23     Sun    1787     4013  -7.3       0   1
##  2012-12-22     Sat    1749     3916  -7.3       0   1
##  2012-11-22     Thu    2425     5325  -7.1       1   1
##  2011-12-07     Wed     705     1535  -7.0       0   3
##  2012-05-14     Mon    2843     5683  -6.2       0   2
##  2012-12-30     Sun    1796     3584  -6.2       0   1
##  2012-11-24     Sat    2277     4401  -5.9       0   1
##  2012-04-22     Sun    1027     1967  -5.8       0   3
##  2011-03-10     Thu     623     1180  -5.7       0   3
##  2012-02-29     Wed    1834     3469  -5.7       0   2
##  2011-10-29     Sat     627     1157  -5.5       0   3
##  2011-09-23     Fri    2395     4271  -5.2       0   2
##  2011-01-02     Sun     801     1413  -5.1       0   2
##  2012-11-25     Sun    2424     4238  -5.0       0   1
##  2011-04-16     Sat     795     1362  -4.8       0   3
##  2011-04-22     Fri    1683     2814  -4.6       0   2
##  2011-01-18     Tue     683     1141  -4.6       0   2
##  2011-04-08     Fri    1471     2446  -4.6       0   2
##  2011-12-23     Fri    2209     3571  -4.3       0   1
##  2011-12-31     Sat    2485     4012  -4.3       0   1
##  2012-10-07     Sun    3510     5541  -4.1       0   2
##  2012-12-27     Thu    2114     3303  -4.0       0   2
##  2011-04-12     Tue    2034     3153  -3.9       0   2
##  2011-03-30     Wed    1536     2353  -3.8       0   2
##  2011-01-01     Sat     985     1498  -3.8       0   2
##  2011-11-25     Fri    2792     4220  -3.7       0   1
##  2012-11-23     Fri    3910     5897  -3.7       0   1
##  2012-01-21     Sat    1301     1933  -3.6       0   2
##  2012-01-01     Sun    2294     3391  -3.5       0   1
##  2011-10-27     Thu    2659     3931  -3.5       0   2
##  2012-03-23     Fri    8362     5518   3.7       0   2
##  2011-12-06     Tue    2594     1703   3.8       0   3
##  2011-11-21     Mon    2765     1805   3.8       0   3
##  2011-09-06     Tue    2710     1763   3.9       0   3
##  2011-07-04     Mon    6043     3924   3.9       1   2
##  2012-03-17     Sat    7836     5024   4.0       0   2
##  2011-03-31     Thu    1685      972   5.0       0   3
##  2012-02-11     Sat    2169     1191   5.4       0   3
```

`score` is how many typical misses the day is from what was expected. `sky` runs from 1 (clear) to 3 (rain or snow).


``` r
par(mar = c(3, 4, 3, 1))
plot(d$date, d$cnt, type = "l", col = "gray60", xlab = "", ylab = "Rentals", main = "Flagged days")
points(d$date[flagged], d$cnt[flagged], pch = 16, col = ifelse(weather$score[flagged] < 0, "firebrick", "darkgreen"))
```

![plot of chunk anomaly-plot](figures/fig-anomaly-plot-1.png)

## 5.1 Are Known Events Found?

A few dates when something out of the ordinary is expected:


``` r
events <- as.Date(c("2011-08-27", "2011-11-24", "2012-10-29", "2012-10-30", "2012-11-22", "2011-12-25", "2012-12-25"))
names_of <- c("Hurricane Irene", "Thanksgiving 2011", "Hurricane Sandy", "Day after Sandy", "Thanksgiving 2012",
              "Christmas 2011", "Christmas 2012")
rows <- match(events, d$date)
data.frame(event = names_of, date = format(events), rentals = d$cnt[rows],
           score_without_weather = round(plain$score[rows], 1), score_with_weather = round(weather$score[rows], 1),
           flagged = abs(weather$score[rows]) > 3.5)
```

```
##                 event       date rentals score_without_weather
## 239   Hurricane Irene 2011-08-27    1115                  -9.0
## 328 Thanksgiving 2011 2011-11-24    1495                  -4.4
## 668   Hurricane Sandy 2012-10-29      22                 -35.1
## 669   Day after Sandy 2012-10-30    1096                 -10.8
## 692 Thanksgiving 2012 2012-11-22    2425                  -3.7
## 359    Christmas 2011 2011-12-25     754                  -8.3
## 725    Christmas 2012 2012-12-25    1013                  -7.8
##     score_with_weather flagged
## 239              -10.2    TRUE
## 328               -8.2    TRUE
## 668              -42.0    TRUE
## 669              -12.4    TRUE
## 692               -7.1    TRUE
## 359              -12.0    TRUE
## 725              -11.2    TRUE
```

All seven are flagged, and the list was written before the results were seen. Hurricane Sandy stands far above everything else.

Many flagged days fall around Christmas and Thanksgiving. The data's `holiday` column marks only official days off, so the model does not know these are special: a better calendar would move them from "unusual" to "expected".

# 6. Limits

* Only two years, so each time of year has been seen once before at most when it is forecast.
* One city's service while it was growing quickly.
* Daily totals say nothing about which stations will run out of bikes.
* A flagged day is unusual, not explained. The reason has to be looked up.

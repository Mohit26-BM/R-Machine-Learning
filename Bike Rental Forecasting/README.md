# Bike Rental Forecasting (R)

Forecasts a bike-share system's daily rentals for the coming week, and finds the unusual days in its history. A learning project.

**[See the full report with code, results and charts](Bike_Rental_Analysis.md)**

## Forecasting the next 7 days

Every week the methods are fitted on all days so far. They are chosen on January to June 2012 and reported on July to December 2012.

| Method | Average miss, choosing period | Average miss, test | Typical miss, test |
| --- | --- | --- | --- |
| **ARIMA (saved)** | **852** | **923** | 9.3% |
| Exponential smoothing | 853 | 946 | 9.5% |
| Random forest | 859 | 966 | 12.0% |
| XGBoost | 871 | 877 | 9.4% |
| Ridge regression | 901 | 1,028 | 12.1% |
| Average of the last 4 weeks | 946 | 970 | 9.6% |
| Same day last week | 1,091 | 1,130 | 12.0% |

Misses are in rentals per day; a typical day in 2012 had about 5,600.

* **The best methods are level.** Choosing ARIMA over the next two is close to a coin toss.
* **A plain four-week average is not far behind:** ARIMA beats it by 10% in the choosing period and 5% in the test.
* **Weather is what's missing.** Told each day's actual weather, XGBoost's miss falls to 649, about 30% lower. That is not a real forecast, so the true gain would be smaller.
* **The 80% range** runs from 0.78 to 1.33 times the forecast, and held 84% of test days.

## Unusual days

A regression on the season, weekday, holiday and weather gives an expected figure for every day. 52 of 731 days are far from it: 44 low and 8 high.

All seven dates listed in advance as likely to be unusual were flagged: Hurricanes Irene and Sandy, the day after Sandy, two Thanksgivings and two Christmases. Sandy, with 22 rentals against about 2,300 expected, stands far above the rest.

Many flagged days are around Christmas and Thanksgiving, because the data marks only official days off.

## Data

Fanaee-T, H. (2013), [Bike Sharing](https://doi.org/10.24432/C5W894), UCI Machine Learning Repository, licensed [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). `day.csv`: 731 days of Capital Bikeshare in Washington D.C., 2011 and 2012.

## Limits

* Only two years, during rapid growth.
* Daily totals say nothing about individual stations.
* A flagged day is unusual, not explained.

## Run it

From this folder:

```r
install.packages(c("forecast", "glmnet", "randomForest", "xgboost", "rmarkdown"))
```

Knit `Bike_Rental_Analysis.Rmd` in RStudio (about 4 minutes). It saves `forecast_settings.rds`.

To forecast the week after the data ends, listing any coming holidays:

```bash
Rscript forecast.R day.csv 2013-01-01
```

The saved method, ARIMA, does not use holidays or weather.

Written with R 4.4 and forecast 9.0.

# Taxi Fare Prediction (R)

Estimates the fare of a New York taxi trip from where it starts and ends, when it starts and how many people ride. A learning project.

A Python version is in [Python_Machine_Learning](https://github.com/Mohit26-BM/Python_Machine_Learning).

**[See the full report with code, results and charts](Taxifare_Analysis.md)**

## Result

| Model | RMSE ($) | MAE ($) | R² | RMSE, five splits | MAE, five splits |
| --- | --- | --- | --- | --- | --- |
| Linear Regression | 4.35 | 2.26 | 0.782 | 4.31 | 2.23 |
| Random Forest | **3.97** | 2.10 | **0.819** | 4.01 | 2.09 |
| XGBoost (saved) | 4.08 | **2.06** | 0.808 | **4.00** | **2.04** |

The first three columns are from 9,636 test trips; the last two average five different splits.

**Random Forest and XGBoost are essentially level.** Which comes first depends on the split and the measure. Both beat Linear Regression by a modest margin, and distance is by far the strongest input.

## Method

- Data: `TaxiFare.csv`, 50,000 trips. Rows with a zero or negative fare, no passengers or more than six, coordinates outside New York, or zero distance are removed.
- Inputs: straight-line distance, passengers, and the hour, weekday, month and year of pickup.
- Timestamps in the data are UTC and are converted to New York time.
- XGBoost decides when to stop training using a validation set taken from the training rows, not the test rows.

## Limits

- Straight-line distance is not the route driven, and there is no traffic, toll or airport flat-rate information.
- The data covers 2009 to 2015. The models cannot extrapolate to other years.
- Some very short trips have large fares, probably because of location errors. They are kept.

## Run it

Open `Taxifare_Analysis.Rmd` in RStudio and knit it, or run the chunks in order with this folder as the working directory. It takes about 15 minutes, mostly the Random Forests.

```r
install.packages(c("randomForest", "xgboost", "rmarkdown"))
```

Written with R 4.4 and xgboost 3.2. Running it saves `xgb_model.json` and `feature_columns.rds`.

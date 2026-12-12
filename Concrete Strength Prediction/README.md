# Concrete Strength Prediction (R)

Estimates the compressive strength of concrete from the amounts in the mix and its age, before any sample is crushed. A learning project, not for structural design.

**[See the full report with code, results and charts](Concrete_Strength_Analysis.md)**

## Result

Error on **mixes the model has never seen**, from five-fold cross-validation repeated five times:

| Model | RMSE (MPa) | MAE (MPa) | R² |
| --- | --- | --- | --- |
| **XGBoost (saved)** | **5.44** | **3.74** | **0.888** |
| Random forest | 5.49 | 3.86 | 0.886 |
| Neural network | 5.75 | 4.09 | 0.875 |
| Linear regression | 7.13 | 5.56 | 0.808 |
| Lasso | 7.16 | 5.57 | 0.806 |
| Ridge | 7.20 | 5.56 | 0.804 |
| Rule of thumb: water/binder and age | 8.36 | 6.43 | 0.736 |
| Average strength (no model) | 16.32 | 13.18 | -0.005 |

* **XGBoost and random forest are level**; the gap is smaller than the variation between repeats.
* A simple rule using only the water/binder ratio and age already explains 74% of the variation.
* About 90% of estimates are within **8.6 MPa** of the measured strength.
* Cement, age and slag matter most to the model.

## Testing on new mixes matters

The data has 427 different mixes, most tested at several ages. Splitting rows at random puts the same mix in training and testing:

| Model | RMSE, random split | RMSE, unseen mixes |
| --- | --- | --- |
| XGBoost | 4.15 | 5.44 |
| Random forest | 4.79 | 5.49 |

The random split makes XGBoost's error look about a quarter smaller than it is.

## Data

Yeh, I. (1998), [Concrete Compressive Strength](https://doi.org/10.24432/C5PK67), UCI Machine Learning Repository, licensed [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). 1,030 samples; 25 exact duplicates are removed.

## Limits

* Laboratory samples from one collection; other materials and curing conditions can behave differently. Curing is not recorded.
* The strongest concretes tend to be underestimated.
* The model should not be used outside the range of mixes it has seen.

## Run it

From this folder:

```r
install.packages(c("glmnet", "randomForest", "xgboost", "nnet", "rmarkdown"))
```

Knit `Concrete_Strength_Analysis.Rmd` in RStudio (about 15 to 20 minutes, mostly tuning inside each fold). It saves `strength_model.rds`.

To estimate one mix (ingredients in kg per cubic metre, age in days):

```bash
Rscript predict.R 350 0 0 175 5 1040 750 28
# cement slag ash water superplasticizer coarseagg fineagg age
```

Written with R 4.4, xgboost 3.2 and glmnet 4.1.

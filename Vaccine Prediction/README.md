# H1N1 Vaccine Uptake Prediction (R)

Estimates whether a survey respondent got the H1N1 (2009 pandemic) vaccine from their attitudes, behaviour, doctor's advice and background. A learning project, not medical advice.

A Python version with a web app is in [Python_Machine_Learning](https://github.com/Mohit26-BM/Python_Machine_Learning).

**[See the full report with code, results and charts](Vaccine_Prediction_Analysis.md)**

## Result

About 21% of respondents were vaccinated, so answering "no" for everyone is already 79% accurate. Models are chosen by 5-fold cross-validation on the training rows; the other columns are from 5,340 test respondents.

| Model | ROC AUC (cross-validation) | ROC AUC (test) | Accuracy | Precision | Recall | F1 |
| --- | --- | --- | --- | --- | --- | --- |
| **XGBoost (saved)** | **0.866** | **0.863** | 0.851 | 0.717 | 0.489 | 0.582 |
| Logistic Regression | 0.858 | 0.854 | 0.849 | 0.709 | 0.486 | 0.577 |
| Random Forest | 0.856 | 0.857 | 0.852 | 0.759 | 0.444 | 0.561 |
| KNN | 0.799 | 0.802 | 0.827 | 0.711 | 0.313 | 0.435 |
| Naive Bayes | 0.789 | 0.803 | 0.748 | 0.444 | 0.735 | 0.553 |
| Decision Tree | 0.766 | 0.770 | 0.828 | 0.638 | 0.444 | 0.523 |

XGBoost leads, but Logistic Regression and Random Forest are close behind.

**Threshold.** At the usual 0.5 cut-off XGBoost finds 49% of vaccinated respondents. The chosen cut-off is **0.30** (picked on the training rows): it finds 67% on the test rows, with precision falling from 72% to 59% (F1 0.627).

**The percentage is close to reality.** In every score band, the average score and the share actually vaccinated differ by a point at most.

On the 2,399 test respondents who answered every question, ROC AUC is 0.858.

## Method

- Data: `h1n1_vaccine_prediction.csv`, 26,707 responses, 32 inputs, split 80/20 before anything else.
- **Unanswered questions are recorded.** 46% gave no health insurance answer, and 11% of them were vaccinated, against 32% of those who said they were insured. A `_missing` column marks such gaps before they are filled, using the training rows only.
- XGBoost's depth and learning rate are chosen by cross-validation on the training rows.

## Limits

- Part of the model's skill comes from which questions people skipped, which tells us about the survey, not about health.
- The opinion questions are coded 1-5, where 3 means "don't know", so they are not a simple low-to-high scale.
- Opinions and behaviour were collected after the vaccine was on offer, so they may be results of getting vaccinated as much as reasons for it.
- One country and one pandemic.
- Inputs include race, sex and income. A real system would need a fairness review before using them.

## Run it

Open `Vaccine_Prediction_Analysis.Rmd` in RStudio and knit it, or run the chunks in order with this folder as the working directory. It takes about 10 minutes, mostly the cross-validation.

```r
install.packages(c("caret", "pROC", "rpart", "e1071", "randomForest", "xgboost", "rmarkdown"))
```

Written with R 4.4 and xgboost 3.2. Running it saves `xgb_model.json` and `model_info.rds`.

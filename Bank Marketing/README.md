# Who Should the Bank Call? (R)

A bank phoned clients to sell a term deposit. This project ranks clients **before the call**, so that a limited number of calls reaches more of those who will say yes. A learning project.

**[See the full report with code, results and charts](Bank_Marketing_Analysis.md)**

## Result

On the newest 20% of clients, using a model trained on the earlier ones:

| Method | AUC, validation periods | AUC, test | Subscribers reached by calling the top fifth |
| --- | --- | --- | --- |
| **XGBoost without date (saved)** | **0.586** | **0.708** | 34% |
| XGBoost | 0.582 | 0.703 | 33% |
| Logistic regression | 0.563 | 0.681 | 36% |
| Random forest | 0.541 | 0.688 | 31% |
| Decision tree | 0.527 | 0.567 | 29% |
| Rule: previous successes first | 0.513 | 0.626 | **36%** |
| Calling at random | 0.500 | 0.500 | 20% |

The model was chosen on the validation periods. What this shows:

* **Calling the top fifth reaches about a third of subscribers**, roughly 1.7 times what random calling would.
* **A one-line rule does as well at the top of the list.** Calling last campaign's successes first is hard to beat; the models are better at ranking everyone else.
* **The signal is weak.** The outcome of the previous campaign matters far more than anything about the client.
* **The percentages are not reliable.** The model predicts much lower chances than what happened. Use it for ordering only.

## Two ways to fool yourself

The share of clients saying yes rose from 3% in the oldest tenth of the data to 47% in the newest.

| XGBoost tested | AUC |
| --- | --- |
| Honestly, the past predicting the future | 0.703 |
| With rows shuffled at random | 0.794 |
| With the length of the call included | 0.796 |

Call length is only known after the call, so it cannot help choose whom to call.

## Data

Moro, S., Rita, P. and Cortez, P. (2014), [Bank Marketing](https://doi.org/10.24432/C5K306), UCI Machine Learning Repository, licensed [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). `bank_marketing.csv` is the file `bank-full.csv`: 45,211 clients of a Portuguese bank, May 2008 to November 2010, in date order.

## Limits

* One bank and one product, over a period that includes a financial crisis.
* Only clients the bank chose to call are in the data.
* Age and marital status are inputs; a real system would need a fairness review.
* Success rates move, so a model like this needs checking and retraining often.

## Run it

From this folder:

```r
install.packages(c("rpart", "randomForest", "xgboost", "rmarkdown"))
```

Knit `Bank_Marketing_Analysis.Rmd` in RStudio (a few minutes). It saves `bank_model.rds`.

To rank a list of clients, in a file with the same columns as the data:

```bash
Rscript score.R clients.csv ranked.csv
```

Written with R 4.4 and xgboost 3.2.

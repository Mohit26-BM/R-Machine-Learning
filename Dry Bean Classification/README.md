# Dry Bean Classification (R)

Tells seven types of dry bean apart from 16 measurements of a photograph of each bean. A learning project.

**[See the full report with code, results and charts](Dry_Bean_Analysis.md)**

## Result

| Method | Accuracy, cross-validation | Accuracy, test | Macro F1, test |
| --- | --- | --- | --- |
| **Support vector machine (saved)** | **0.932** | **0.927** | **0.941** |
| XGBoost | 0.928 | 0.924 | 0.938 |
| Random forest | 0.927 | 0.920 | 0.934 |
| Logistic regression | 0.927 | 0.923 | 0.936 |
| K nearest neighbours | 0.925 | 0.919 | 0.933 |
| Linear discriminant analysis | 0.903 | 0.907 | 0.923 |
| Always naming the most common type | 0.262 | 0.262 | 0.059 |

The model was chosen by cross-validation; the test set is 2,712 beans.

* **The top five methods are very close.** On a test set this size an accuracy is uncertain by about 1 point.
* **Sira and Dermason cause half the mistakes** (97 of 197). Bombay beans, which are much larger, are never mistaken.
* **Doubtful beans can be set aside.** Answering only when the probability is at least 0.9 covers 80% of beans, at 98% accuracy.
* **Six principal components are enough:** 0.924 accuracy, against 0.927 with all the information.

## Data

*Dry Bean Dataset* (2020), [UCI Machine Learning Repository](https://doi.org/10.24432/C50S4B), licensed [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), introduced by Koklu and Ozkan (2020). `dry_beans.csv` is the original spreadsheet saved as CSV: 13,611 beans, of which 68 exact duplicates are removed.

## Limits

* One photographic set-up. Another camera or lighting would change the measurements.
* Only these seven types: anything else is still given one of the seven names.
* The data does not say which beans share a photograph or seed lot, so results on a new lot may be lower.

## Run it

From this folder:

```r
install.packages(c("e1071", "randomForest", "xgboost", "rmarkdown"))
```

Knit `Dry_Bean_Analysis.Rmd` in RStudio (about 3 minutes). It saves `bean_model.rds`.

To name the beans in a file of measurements:

```bash
Rscript classify.R beans.csv named.csv
```

Written with R 4.4, e1071 1.7 and xgboost 3.2.

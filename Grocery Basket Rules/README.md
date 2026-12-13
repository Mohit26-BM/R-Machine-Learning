# What Is Bought Together? (R)

Finds which groceries are bought together, checks which of those patterns are real, and tests whether they help suggest an item. A learning project.

**[See the full report with code, results and charts](Grocery_Rules_Analysis.md)**

## Result

**Most association rules would appear even if items had nothing to do with each other.** Big baskets and popular items are enough to produce them.

To see how many, the baskets are shuffled: every basket keeps its size and every item is bought exactly as often, but the pairings are mixed up.

| Minimum support and confidence | Rules, real baskets | Rules, shuffled baskets |
| --- | --- | --- |
| 0.010 and 0.25 | 170 | 139 |
| 0.005 and 0.25 | 662 | 554 |
| 0.005 and 0.40 | 270 | 96 |
| 0.001 and 0.50 | 4,683 | 2,249 |

* **375 of 662 rules** are statistically significant, not just longer versions of simpler rules, and stronger than in all ten shuffled copies.
* **The clearest ones are kitchen habits:** herbs, onions or beef with root vegetables; berries with cream; one fruit with another. They are 1.8 to 2.6 times what shuffled baskets give.
* **The rules are stable:** 99% of rules found in half the data still have a lift above 1 in the other half.
* **Apriori and Eclat agree**, finding the same 1,001 frequent item groups.

## Suggesting an item

One item is hidden from each test basket. Is it among five suggestions?

| Method | Found in the top 5 | First suggestion correct |
| --- | --- | --- |
| **Association rules (saved)** | **27.8%** | **10.0%** |
| Item similarity | 27.6% | 9.0% |
| Best sellers, the same for everyone | 27.2% | 8.2% |
| Naive Bayes | 23.9% | 6.5% |

**The basket barely helps.** On 1,519 baskets the figures are uncertain by about 2 points, so the best method is not meaningfully better than naming the best sellers.

## Data

The `Groceries` dataset included in the R package [`arules`](https://cran.r-project.org/package=arules) (Hahsler, Hornik and Reutterer, 2006): one month of receipts from a grocery shop, 9,835 baskets and 169 kinds of item. It is loaded from the package, so there is no data file here.

## Limits

* One shop and one month.
* Items are broad groups; quantities and prices are not recorded.
* Bought together does not mean that suggesting one sells the other.

## Run it

From this folder:

```r
install.packages(c("arules", "rmarkdown"))
```

Knit `Grocery_Rules_Analysis.Rmd` in RStudio (about a minute). It saves `suggester.rds`.

```bash
Rscript suggest.R "herbs" "onions"
Rscript suggest.R --items          # lists the item names
```

Written with R 4.4 and arules 1.7.

# What Is Bought Together?



# Goal

Find which groceries are bought together, check which of those patterns are real, and use them to **suggest an item** to add to a basket.

**Data:** the `Groceries` dataset in the R package `arules` (Hahsler, Hornik and Reutterer, 2006): one month of till receipts from a grocery shop, 9,835 baskets of 169 kinds of item.

# 1. The Baskets


``` r
source("models.R")
baskets <- load_baskets()
baskets
```

```
## transactions in sparse format with
##  9835 transactions (rows) and
##  169 items (columns)
```

``` r
summary(size(baskets))
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
##   1.000   2.000   3.000   4.409   6.000  32.000
```


``` r
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
hist(size(baskets), breaks = 0:32, col = "steelblue", main = "Items in a basket", xlab = "Items")
top <- sort(itemFrequency(baskets), decreasing = TRUE)[15:1]
par(mar = c(4, 10, 3, 1))
barplot(top, horiz = TRUE, las = 1, col = "steelblue", cex.names = 0.8, main = "Most bought", xlab = "Share of baskets")
```

![plot of chunk sizes](figures/fig-sizes-1.png)

# 2. Rules

A rule such as *{butter} → {whole milk}* is described by:

* **support**: the share of all baskets holding both sides,
* **confidence**: of the baskets with the left side, the share that also have the right,
* **lift**: confidence divided by how common the right side is anyway. 1 means no connection.

## 2.1 How Many Rules Appear Without Any Real Connection?

A person with a big basket has more of everything in it, and popular items land together often. Both produce "rules" even when no item has anything to do with another. To measure this, the baskets are **shuffled**: every basket keeps its size and every item is bought exactly as often, but which items sit together is mixed up.


``` r
copies <- lapply(1:10, function(i) shuffle_baskets(baskets, i))
stopifnot(all(size(copies[[1]]) == size(baskets)), all(itemFrequency(copies[[1]]) == itemFrequency(baskets)))

settings <- data.frame(support = c(0.01, 0.005, 0.005, 0.002, 0.001),
                       confidence = c(0.25, 0.25, 0.4, 0.4, 0.5))
count <- function(data, i) {
  rules <- mine_rules(data, settings$support[i], settings$confidence[i])
  c(rules = length(rules), strong = sum(quality(rules)$lift > 2))
}
real <- t(sapply(seq_len(nrow(settings)), count, data = baskets))
chance <- Reduce(`+`, lapply(copies[1:3], function(x) t(sapply(seq_len(nrow(settings)), count, data = x)))) / 3
data.frame(settings, rules = real[, "rules"], rules_in_shuffled = round(chance[, "rules"]),
           lift_over_2 = real[, "strong"], lift_over_2_in_shuffled = round(chance[, "strong"]))
```

```
##   support confidence rules rules_in_shuffled lift_over_2
## 1   0.010       0.25   170               139          57
## 2   0.005       0.25   662               554         325
## 3   0.005       0.40   270                96         174
## 4   0.002       0.40  1850               986        1503
## 5   0.001       0.50  4683              2249        4509
##   lift_over_2_in_shuffled
## 1                       0
## 2                      32
## 3                       9
## 4                     505
## 5                    2061
```

**Most rules, by number, would appear anyway.** At support 0.005 and confidence 0.25 there are 662 rules in the real baskets and 554 in shuffled ones. Stricter settings separate the two much better.

## 2.2 The Rules Kept

A rule is kept only if it passes three checks:

1. it is stronger than independent items would give, allowing for the number of rules tried,
2. it is not just a longer version of a simpler rule,
3. its lift is higher than in **every one of ten shuffled copies**.


``` r
rules <- mine_rules(baskets, support = 0.005, confidence = 0.25)
cat("Rules found:", length(rules), "\n")
```

```
## Rules found: 662
```

``` r
tested <- is.significant(rules, baskets, method = "fisher", adjust = "bonferroni")
repeated <- is.redundant(rules)

lift_shuffled <- sapply(copies, function(x) interestMeasure(rules, measure = "lift", transactions = x, reuse = FALSE))
quality(rules)$lift_shuffled <- rowMeans(lift_shuffled)
quality(rules)$extra <- quality(rules)$lift / quality(rules)$lift_shuffled
above <- quality(rules)$lift > apply(lift_shuffled, 1, max)

cat("Typical lift of these rules:", round(median(quality(rules)$lift), 2),
    "  of the same rules in shuffled baskets:", round(median(quality(rules)$lift_shuffled), 2), "\n")
```

```
## Typical lift of these rules: 1.99   of the same rules in shuffled baskets: 1.7
```

``` r
cat("Pass check 1:", sum(tested), "\n")
```

```
## Pass check 1: 557
```

``` r
cat("Pass checks 1 and 2:", sum(tested & !repeated), "\n")
```

```
## Pass checks 1 and 2: 545
```

``` r
kept <- rules[tested & !repeated & above]
cat("Pass all three:", length(kept), "\n")
```

```
## Pass all three: 375
```


``` r
q <- quality(kept)
shade <- hcl.colors(20, "Blues", rev = TRUE)[cut(q$extra, 20)]
par(mar = c(4, 4, 3, 1))
plot(q$support, q$confidence, pch = 16, col = shade, xlab = "Support", ylab = "Confidence",
     main = "Kept rules (darker = further above shuffled)")
```

![plot of chunk rules-plot](figures/fig-rules-plot-1.png)

The strongest, ranked by `extra`: how many times higher the lift is than the same rule reaches in shuffled baskets.


``` r
show <- function(x) data.frame(rule = labels(x), round(quality(x)[, c("support", "confidence", "lift", "lift_shuffled", "extra")], 2), row.names = NULL)
show(head(sort(kept, by = "extra"), 12))
```

```
##                                                               rule support
## 1                                     {herbs} => {root vegetables}    0.01
## 2                                {berries} => {whipped/sour cream}    0.01
## 3                   {onions,other vegetables} => {root vegetables}    0.01
## 4                {other vegetables,butter} => {whipped/sour cream}    0.01
## 5                                     {sliced cheese} => {sausage}    0.01
## 6                                {tropical fruit,curd} => {yogurt}    0.01
## 7                                      {beef} => {root vegetables}    0.02
## 8                     {citrus fruit,pip fruit} => {tropical fruit}    0.01
## 9                     {citrus fruit,tropical fruit} => {pip fruit}    0.01
## 10                                   {onions} => {root vegetables}    0.01
## 11 {citrus fruit,other vegetables,whole milk} => {root vegetables}    0.01
## 12                {pip fruit,other vegetables} => {tropical fruit}    0.01
##    confidence lift lift_shuffled extra
## 1        0.43 3.96          1.50  2.64
## 2        0.27 3.80          1.67  2.27
## 3        0.40 3.67          1.86  1.97
## 4        0.29 4.04          2.06  1.96
## 5        0.29 3.05          1.56  1.95
## 6        0.51 3.69          1.91  1.93
## 7        0.33 3.04          1.58  1.93
## 8        0.40 3.85          2.01  1.92
## 9        0.28 3.71          1.99  1.87
## 10       0.30 2.80          1.51  1.86
## 11       0.45 4.09          2.22  1.84
## 12       0.36 3.45          1.89  1.83
```

The clearest connections look like cooking and shopping habits: herbs, onions and beef with root vegetables, berries with cream, and one fruit with another. Even the strongest of these are only about 1.8 to 2.6 times what shuffled baskets give, far less than a plain lift of 4 suggests.

Rules that point at whole milk have high confidence mostly because whole milk is in so many baskets:


``` r
show(head(sort(kept[rhs(kept) %in% "whole milk"], by = "confidence"), 5))
```

```
##                                                           rule support
## 1      {tropical fruit,root vegetables,yogurt} => {whole milk}    0.01
## 2 {pip fruit,root vegetables,other vegetables} => {whole milk}    0.01
## 3                  {butter,whipped/sour cream} => {whole milk}    0.01
## 4               {pip fruit,whipped/sour cream} => {whole milk}    0.01
## 5                              {butter,yogurt} => {whole milk}    0.01
##   confidence lift lift_shuffled extra
## 1       0.70 2.74          1.93  1.42
## 2       0.68 2.64          1.91  1.38
## 3       0.66 2.58          1.79  1.44
## 4       0.65 2.54          1.77  1.44
## 5       0.64 2.50          1.70  1.47
```

## 2.3 Do They Hold in Baskets Not Used to Find Them?

Rules are found in one half of the baskets and measured again in the other half.


``` r
set.seed(11)
half <- sample(length(baskets), length(baskets) %/% 2)
first <- baskets[half]
second <- baskets[-half]
found <- mine_rules(first, support = 0.005, confidence = 0.25)
again <- interestMeasure(found, measure = c("confidence", "lift"), transactions = second, reuse = FALSE)
par(mar = c(4, 4, 3, 1))
plot(quality(found)$lift, again$lift, pch = 16, col = rgb(0.15, 0.4, 0.6, 0.5),
     xlab = "Lift in the half used to find the rule", ylab = "Lift in the other half", main = "Rules on new baskets")
abline(0, 1, col = "red")
abline(h = 1, lty = 2, col = "gray")
```

![plot of chunk holdout](figures/fig-holdout-1.png)

``` r
cat("Rules found in the first half:", length(found), "\n")
```

```
## Rules found in the first half: 649
```

``` r
cat("Still with lift above 1 in the second half:", round(mean(again$lift > 1, na.rm = TRUE), 3), "\n")
```

```
## Still with lift above 1 in the second half: 0.988
```

``` r
cat("Typical lift:", round(median(quality(found)$lift), 2), "where found,", round(median(again$lift, na.rm = TRUE), 2), "on new baskets\n")
```

```
## Typical lift: 2.01 where found, 1.97 on new baskets
```

The rules hold up on new baskets. That shows they are **stable**, not that the items are connected: the effect of basket size holds up too.

# 3. Apriori and Eclat

Two ways to find the item groups that appear often enough. They must give the same answer; they differ in how they search.


``` r
a <- apriori(baskets, parameter = list(support = 0.005, target = "frequent itemsets"), control = list(verbose = FALSE))
e <- eclat(baskets, parameter = list(support = 0.005), control = list(verbose = FALSE))
cat("Frequent item groups:  Apriori", length(a), "  Eclat", length(e), "\n")
```

```
## Frequent item groups:  Apriori 1001   Eclat 1001
```

``` r
cat("Same groups found:", setequal(labels(a), labels(e)), "\n")
```

```
## Same groups found: TRUE
```

# 4. Suggesting an Item

The test: **hide one item from a basket and see whether it is suggested.** Baskets are split into 60% to learn from, 20% to choose the method, and 20% for the final figures.


``` r
m <- as_table(baskets)
set.seed(21)
part <- sample(rep(c("train", "choose", "test"), times = round(c(0.6, 0.2, 0.2) * nrow(m))), nrow(m))
train <- m[part == "train", ]
choose <- hide_one(m[part == "choose", ], seed = 1)
test <- hide_one(m[part == "test", ], seed = 2)

models <- lapply(METHODS, function(fit) fit(train))
evaluate <- function(set) t(sapply(models, function(model) {
  rank <- rank_of_hidden(model, set)
  c(top1 = mean(rank == 1), top5 = mean(rank <= 5), top10 = mean(rank <= 10))
}))
on_choose <- evaluate(choose)
on_test <- evaluate(test)
cat("Baskets tested (two items or more):", length(test$hidden), "\n")
```

```
## Baskets tested (two items or more): 1519
```

``` r
cat("\nChoosing set:\n"); print(round(on_choose, 3))
```

```
## 
## Choosing set:
```

```
##                    top1  top5 top10
## Best sellers      0.079 0.268 0.374
## Association rules 0.087 0.285 0.397
## Item similarity   0.097 0.274 0.392
## Naive Bayes       0.066 0.226 0.340
```

``` r
cat("\nTest set:\n"); print(round(on_test, 3))
```

```
## 
## Test set:
```

```
##                    top1  top5 top10
## Best sellers      0.082 0.272 0.376
## Association rules 0.100 0.278 0.392
## Item similarity   0.090 0.276 0.397
## Naive Bayes       0.065 0.239 0.333
```

``` r
best <- rownames(on_choose)[which.max(on_choose[, "top5"])]
cat("\nChosen (most often in the top 5 on the choosing set):", best, "\n")
```

```
## 
## Chosen (most often in the top 5 on the choosing set): Association rules
```

`top5` is the share of baskets in which the hidden item was among the five suggestions.


``` r
par(mar = c(4, 9, 3, 1))
shown <- on_test[order(on_test[, "top5"]), "top5"]
barplot(shown, horiz = TRUE, las = 1, col = "steelblue", xlab = "Hidden item among five suggestions",
        main = "Test baskets", xlim = c(0, max(shown) * 1.15))
```

![plot of chunk suggest-plot](figures/fig-suggest-plot-1.png)

**The baskets barely help with suggesting.** The chosen method finds the hidden item in its top five 27.8% of the time, against 27.2% for simply naming the best sellers. On 1,519 baskets a figure like this is uncertain by about 2 points, so there is no real difference. It does a little better at the first suggestion (10.0% against 8.2%).

## 4.1 Where Is the Improvement?

Some hidden items are best sellers, which anyone could guess. The rest are harder.


``` r
popular_five <- order(colMeans(train), decreasing = TRUE)[1:10]
common <- test$hidden %in% popular_five
t(sapply(models, function(model) {
  hit <- rank_of_hidden(model, test) <= 5
  c(hidden_item_is_top10_seller = mean(hit[common]), any_other_item = mean(hit[!common]))
})) |> round(3)
```

```
##                   hidden_item_is_top10_seller any_other_item
## Best sellers                            0.778          0.000
## Association rules                       0.744          0.027
## Item similarity                         0.740          0.026
## Naive Bayes                             0.576          0.058
```

``` r
cat("Share of hidden items that are top-10 sellers:", round(mean(common), 3), "\n")
```

```
## Share of hidden items that are top-10 sellers: 0.35
```

Best sellers can never suggest anything outside the top few. The other methods sometimes find a less common item, but only rarely.

# 5. Save the Suggester


``` r
final <- METHODS[[best]](m)
saveRDS(list(name = best, score = final, items = colnames(m)), "suggester.rds")
cat("Saved:", best, "\n")
```

```
## Saved: Association rules
```

# 6. Limits

* One shop, one month. Seasons and other shops will differ.
* Items are broad groups ("other vegetables"), not products, and quantities and prices are not recorded.
* Bought together is not caused by: suggesting an item may not make anyone buy more.
* The hidden-item test measures what people already buy, not what a suggestion would add.

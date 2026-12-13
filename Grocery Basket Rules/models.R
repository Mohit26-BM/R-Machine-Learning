# Data, rule mining and suggestion methods, shared by the analysis and suggest.R.
#
# Every "fit_" function learns from training baskets (a 0/1 matrix, one row per basket) and returns
# a function that scores all items for each of some new baskets: higher means "suggest first".

suppressWarnings(suppressMessages({
  library(Matrix)
  library(arules)
}))

load_baskets <- function() {
  data("Groceries", package = "arules", envir = environment())
  Groceries
}

# transactions <-> 0/1 matrix with one row per basket and one column per item
as_table <- function(baskets) {
  m <- t(as(baskets, "ngCMatrix")) * 1
  colnames(m) <- itemLabels(baskets)
  as.matrix(m)
}
as_baskets <- function(m) as(m > 0, "transactions")

mine_rules <- function(baskets, support, confidence, maxlen = 4) {
  apriori(baskets, parameter = list(support = support, confidence = confidence, minlen = 2, maxlen = maxlen),
          control = list(verbose = FALSE))
}

# The same baskets with the pairings mixed up: two baskets at a time trade the items they do not
# share. Every basket keeps its size and every item is bought exactly as often as before.
shuffle_baskets <- function(baskets, seed, trades = 5 * length(baskets)) {
  set.seed(seed)
  lists <- as(baskets, "list")
  n <- length(lists)
  for (step in seq_len(trades)) {
    pair <- sample.int(n, 2)
    a <- lists[[pair[1]]]
    b <- lists[[pair[2]]]
    in_b <- a %in% b
    only_a <- a[!in_b]
    only_b <- b[!b %in% a]
    pool <- c(only_a, only_b)
    pool <- pool[sample.int(length(pool))]
    taken <- seq_along(only_a)
    shared <- a[in_b]
    lists[[pair[1]]] <- c(shared, pool[taken])
    lists[[pair[2]]] <- c(shared, pool[setdiff(seq_along(pool), taken)])
  }
  as(lists, "transactions")[, itemLabels(baskets)]
}

# ---- suggestion methods ----------------------------------------------------------------------
# the same best sellers for everyone
fit_popular <- function(train) {
  popularity <- colMeans(train)
  function(new) matrix(popularity, nrow(new), ncol(train), byrow = TRUE, dimnames = list(NULL, colnames(train)))
}

# items that tend to share a basket with the ones already chosen
fit_similar <- function(train) {
  together <- crossprod(train)
  count <- diag(together)
  similarity <- together / sqrt(outer(count, count))
  similarity[!is.finite(similarity)] <- 0           # items never bought in the training baskets
  diag(similarity) <- 0
  popularity <- colMeans(train)
  function(new) new %*% similarity + rep(popularity, each = nrow(new)) * 1e-6   # ties: best seller first
}

# how likely each item is, given the basket, treating the basket's items as separate clues
fit_bayes <- function(train, smoothing = 5) {
  together <- crossprod(train)
  count <- diag(together)
  popularity <- (count + 0.5) / (nrow(train) + 1)  # never zero, for items unseen in training
  # evidence[i, j]: how much seeing item i changes the odds of item j
  given <- sweep(together + smoothing * popularity, 2, count + smoothing, "/")
  evidence <- log(given / popularity)
  diag(evidence) <- 0
  function(new) new %*% evidence + rep(log(popularity), each = nrow(new))
}

# the most confident rule that applies; best sellers where no rule does
fit_rules <- function(train) {
  rules <- mine_rules(as_baskets(train), support = 0.001, confidence = 0.05, maxlen = 3)
  confidence <- quality(rules)$confidence
  target <- max.col(as(rhs(rules)@data, "matrix") |> t(), ties.method = "first")
  popularity <- colMeans(train)
  function(new) {
    applies <- as(is.subset(lhs(rules), as_baskets(new), sparse = TRUE), "TsparseMatrix")
    score <- matrix(popularity * 1e-6, nrow(new), ncol(train), byrow = TRUE, dimnames = list(NULL, colnames(train)))
    found <- data.frame(basket = applies@j + 1, item = target[applies@i + 1], confidence = confidence[applies@i + 1])
    if (nrow(found)) {
      found <- found[order(found$confidence), ]              # the largest is written last and stays
      score[cbind(found$basket, found$item)] <- found$confidence
    }
    score
  }
}

METHODS <- list(
  "Best sellers" = fit_popular,
  "Association rules" = fit_rules,
  "Item similarity" = fit_similar,
  "Naive Bayes" = fit_bayes
)

# ---- testing: hide one item from each basket and see whether it is suggested -----------------
hide_one <- function(m, seed) {
  set.seed(seed)
  m <- m[rowSums(m) >= 2, ]
  hidden <- apply(m, 1, function(row) { chosen <- which(row == 1); chosen[sample.int(length(chosen), 1)] })
  visible <- m
  visible[cbind(seq_len(nrow(m)), hidden)] <- 0
  list(visible = visible, hidden = hidden)
}

# position of the hidden item among the items not already in the basket (1 = suggested first)
rank_of_hidden <- function(model, test) {
  score <- model(test$visible)
  score[test$visible == 1] <- -Inf
  chosen <- score[cbind(seq_along(test$hidden), test$hidden)]
  rowSums(score > chosen) + 1
}

suggest <- function(model, basket, items, n = 5) {
  new <- matrix(as.numeric(items %in% basket), 1, dimnames = list(NULL, items))
  score <- model(new)[1, ]
  score[new[1, ] == 1] <- -Inf
  names(sort(score, decreasing = TRUE))[seq_len(n)]
}

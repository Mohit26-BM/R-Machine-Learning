# Data preparation, clustering helpers and song search, shared by the analysis and similar.R.

suppressWarnings(suppressMessages({
  library(cluster)
  library(dbscan)
}))

# what a song sounds like. Key is left out (it is a circular code, not a quantity),
# and so is length. Views and streams measure popularity, not sound.
SOUND <- c("Danceability", "Energy", "Loudness", "Speechiness", "Acousticness",
           "Instrumentalness", "Liveness", "Valence", "Tempo")
SKEWED <- c("Speechiness", "Instrumentalness", "Liveness")

# one row per song: the file repeats a song once for every artist on it
load_songs <- function(path = "songs.csv") {
  d <- read.csv(path, encoding = "UTF-8")
  d <- d[complete.cases(d[, SOUND]) & d$Tempo > 0, ]       # a tempo of 0 means it was not detected
  artists <- vapply(split(d$Artist, d$Uri), function(a) paste(unique(a), collapse = "; "), "")
  d <- d[!duplicated(d$Uri), ]
  d$Artists <- unname(artists[d$Uri])
  rownames(d) <- NULL
  d
}

# log the lopsided features, then put every feature on the same scale
sound_matrix <- function(d) {
  x <- as.matrix(d[, SOUND])
  x[, SKEWED] <- log10(x[, SKEWED] + 0.001)
  scale(x)
}

# ---- k-means --------------------------------------------------------------------------------
run_kmeans <- function(x, k, seed = 1) {
  set.seed(seed)
  kmeans(x, centers = k, nstart = 20, iter.max = 100, algorithm = "Lloyd")
}

nearest_centre <- function(x, centres) {
  distance <- sapply(seq_len(nrow(centres)), function(i) colSums((t(x) - centres[i, ])^2))
  max.col(-distance, ties.method = "first")
}

# agreement between two groupings of the same songs: 1 is identical, 0 is what chance gives
adjusted_rand <- function(a, b) {
  t <- table(a, b)
  pairs <- function(n) sum(n * (n - 1) / 2)
  total <- pairs(length(a))
  expected <- pairs(rowSums(t)) * pairs(colSums(t)) / total
  (pairs(t) - expected) / ((pairs(rowSums(t)) + pairs(colSums(t))) / 2 - expected)
}

# cluster two separate random samples and see whether they would sort all songs the same way
stability <- function(x, k, times = 20) {
  mean(sapply(seq_len(times), function(i) {
    set.seed(1000 + i)
    first <- sample(nrow(x), nrow(x) %/% 2)
    second <- setdiff(seq_len(nrow(x)), first)
    a <- nearest_centre(x, run_kmeans(x[first, ], k, i)$centers)
    b <- nearest_centre(x, run_kmeans(x[second, ], k, i)$centers)
    adjusted_rand(a, b)
  }))
}

# how much closer songs are to their own group than to the next one (-1 to 1), on a sample
silhouette_of <- function(x, groups, size = 4000) {
  set.seed(5)
  rows <- sample(nrow(x), min(size, nrow(x)))
  mean(silhouette(groups[rows], dist(x[rows, ]))[, "sil_width"])
}

# made-up songs with the same spread and the same correlations as the real ones, but no groups:
# one single cloud, reshaped feature by feature
ungrouped_copy <- function(x, seed) {
  set.seed(seed)
  normal_scores <- apply(x, 2, function(v) qnorm((rank(v, ties.method = "random") - 0.5) / length(v)))
  cloud <- matrix(rnorm(length(x)), nrow(x)) %*% chol(cor(normal_scores))
  copy <- sapply(seq_len(ncol(x)), function(j) sort(x[, j])[rank(cloud[, j], ties.method = "first")])
  colnames(copy) <- colnames(x)
  copy
}

# ---- songs that sound alike -----------------------------------------------------------------
most_alike <- function(x, row, n = 10) {
  distance <- sqrt(colSums((t(x) - x[row, ])^2))
  distance[row] <- Inf
  order(distance)[seq_len(n)]
}

# Do Songs Fall Into Natural Groups?



# Goal

Group songs by **how they sound**, using Spotify's audio features and no genre labels, and check honestly whether the groups are real.

**Data:** Salvatore Rastelli, *Spotify and Youtube*, [Kaggle](https://www.kaggle.com/datasets/salvatorerastelli/spotify-and-youtube), published as CC0 (public domain), collected on 7 February 2023. It lists popular songs of about two thousand artists. `songs.csv` keeps the names, the audio features and the play counts.

# 1. Load and Clean


``` r
source("models.R")
raw <- read.csv("songs.csv", encoding = "UTF-8")
d <- load_songs()
cat("Rows in the file:", nrow(raw), "\n")
```

```
## Rows in the file: 20718
```

``` r
cat("Rows with no audio features:", sum(!complete.cases(raw[, SOUND])), "  with no tempo:", sum(raw$Tempo == 0, na.rm = TRUE), "\n")
```

```
## Rows with no audio features: 2   with no tempo: 17
```

``` r
cat("Songs kept, one row each:", nrow(d), "\n")
```

```
## Songs kept, one row each: 18847
```

A song by several artists appears once for each of them. Left like that, those songs would count several times, so they are merged.

# 2. The Audio Features


``` r
par(mfrow = c(3, 3), mar = c(3, 3, 2, 1))
for (f in SOUND) hist(d[[f]], breaks = 40, main = f, xlab = "", col = "steelblue", border = NA)
```

![plot of chunk features](figures/fig-features-1.png)

Speechiness, instrumentalness and liveness pile up near zero with a long tail, so their logarithm is used. Every feature is then put on the same scale.


``` r
x <- sound_matrix(d)
round(cor(x), 2)
```

```
##                  Danceability Energy Loudness Speechiness Acousticness
## Danceability             1.00   0.22     0.33        0.29        -0.27
## Energy                   0.22   1.00     0.74        0.18        -0.66
## Loudness                 0.33   0.74     1.00        0.12        -0.54
## Speechiness              0.29   0.18     0.12        1.00        -0.15
## Acousticness            -0.27  -0.66    -0.54       -0.15         1.00
## Instrumentalness        -0.27  -0.22    -0.47       -0.15         0.18
## Liveness                -0.10   0.15     0.09        0.08        -0.04
## Valence                  0.46   0.38     0.30        0.10        -0.20
## Tempo                   -0.09   0.16     0.14        0.07        -0.13
##                  Instrumentalness Liveness Valence Tempo
## Danceability                -0.27    -0.10    0.46 -0.09
## Energy                      -0.22     0.15    0.38  0.16
## Loudness                    -0.47     0.09    0.30  0.14
## Speechiness                 -0.15     0.08    0.10  0.07
## Acousticness                 0.18    -0.04   -0.20 -0.13
## Instrumentalness             1.00    -0.08   -0.24 -0.05
## Liveness                    -0.08     1.00    0.00  0.01
## Valence                     -0.24     0.00    1.00  0.09
## Tempo                       -0.05     0.01    0.09  1.00
```

# 3. Principal Components


``` r
parts <- prcomp(x)
round(cumsum(parts$sdev^2) / sum(parts$sdev^2), 3)
```

```
## [1] 0.334 0.474 0.589 0.697 0.795 0.885 0.939 0.982 1.000
```

``` r
round(parts$rotation[, 1:3], 2)
```

```
##                    PC1   PC2   PC3
## Danceability     -0.32 -0.58  0.02
## Energy           -0.48  0.28 -0.10
## Loudness         -0.49  0.17 -0.07
## Speechiness      -0.20 -0.23  0.50
## Acousticness      0.42 -0.24  0.19
## Instrumentalness  0.31  0.15 -0.24
## Liveness         -0.07  0.39  0.75
## Valence          -0.33 -0.34 -0.13
## Tempo            -0.11  0.39 -0.24
```


``` r
set.seed(1)
shown <- sample(nrow(x), 5000)
smoothScatter(parts$x[, 1], parts$x[, 2], xlab = "First component", ylab = "Second component",
              main = "All songs on the two main components")
```

![plot of chunk pca-plot](figures/fig-pca-plot-1.png)

# 4. How Many Groups?

For each number of groups, three things are measured:

* **silhouette**: are songs closer to their own group than to the next one?
* **stability**: do two separate halves of the data give the same groups?
* **the same two for made-up data with no groups in it**, with the same spread and correlations. A real grouping should beat this clearly.


``` r
library(parallel)

ks <- 2:10
datasets <- c(list(x), lapply(1:3, function(i) ungrouped_copy(x, i)))   # the real songs, then three copies
jobs <- expand.grid(k = ks, data = seq_along(datasets))

run_job <- function(j) {
  m <- datasets[[jobs$data[j]]]
  k <- jobs$k[j]
  c(silhouette = silhouette_of(m, run_kmeans(m, k)$cluster), stability = stability(m, k))
}

cl <- makeCluster(max(1, min(10, detectCores() - 2)))
here <- getwd()
clusterExport(cl, "here", envir = environment())
invisible(clusterEvalQ(cl, { setwd(here); source("models.R") }))
clusterExport(cl, c("datasets", "jobs"), envir = environment())
environment(run_job) <- globalenv()
measured <- do.call(rbind, parLapplyLB(cl, seq_len(nrow(jobs)), run_job))
stopCluster(cl)

real <- measured[jobs$data == 1, ]
fake <- lapply(ks, function(k) t(measured[jobs$data > 1 & jobs$k == k, ]))
table_k <- data.frame(
  groups = ks,
  silhouette = real[, "silhouette"],
  silhouette_no_groups = sapply(fake, function(f) mean(f["silhouette", ])),
  stability = real[, "stability"],
  stability_no_groups = sapply(fake, function(f) mean(f["stability", ]))
)
print(round(table_k, 3), row.names = FALSE)
```

```
##  groups silhouette silhouette_no_groups stability stability_no_groups
##       2      0.276                0.184     0.962               0.942
##       3      0.135                0.183     0.392               0.565
##       4      0.147                0.134     0.583               0.912
##       5      0.149                0.132     0.887               0.897
##       6      0.155                0.135     0.875               0.868
##       7      0.155                0.132     0.799               0.722
##       8      0.152                0.124     0.900               0.800
##       9      0.149                0.119     0.679               0.763
##      10      0.142                0.115     0.860               0.660
```


``` r
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
for (measure_name in c("silhouette", "stability")) {
  both <- table_k[, c(measure_name, paste0(measure_name, "_no_groups"))]
  matplot(ks, both, type = "b", pch = c(16, 1), lty = 1:2, col = c("steelblue", "gray50"),
          ylim = range(0, both), xlab = "Number of groups", ylab = "", main = measure_name)
  legend("bottomleft", c("real songs", "no-group copy"), pch = c(16, 1), col = c("steelblue", "gray50"), cex = 0.7)
}
```

![plot of chunk choose-k-plot](figures/fig-choose-k-plot-1.png)

**Rule used to choose:** among numbers of groups that are stable (stability of at least 0.9), take the one whose silhouette beats the no-group copy by the most.


``` r
excess <- table_k$silhouette - table_k$silhouette_no_groups
stable <- table_k$stability >= 0.9
k <- if (any(stable)) ks[stable][which.max(excess[stable])] else ks[which.max(table_k$stability)]
chosen <- table_k[table_k$groups == k, ]
cat("Chosen number of groups:", k, "\n")
```

```
## Chosen number of groups: 2
```

``` r
cat("Silhouette:", round(chosen$silhouette, 3), "  in made-up data with no groups:", round(chosen$silhouette_no_groups, 3), "\n")
```

```
## Silhouette: 0.276   in made-up data with no groups: 0.184
```

A silhouette near 1 means well separated groups; below about 0.25 the groups run into each other.

Only **two** groups pass the rule. They are stable, but weakly separated: the silhouette is low, and only moderately above that of the made-up data. Larger numbers of groups do little better than data with no groups at all.

# 5. The Groups


``` r
model <- run_kmeans(x, k)
group <- factor(match(model$cluster, order(-table(model$cluster))), levels = 1:k)   # largest first
profile <- aggregate(as.data.frame(x), list(group = group), mean)
cat("Songs in each group:\n"); print(table(group))
```

```
## Songs in each group:
```

```
## group
##     1     2 
## 15000  3847
```

``` r
print(data.frame(group = profile$group, round(profile[, -1], 2)), row.names = FALSE)
```

```
##  group Danceability Energy Loudness Speechiness Acousticness Instrumentalness
##      1         0.22   0.36     0.31        0.14        -0.34            -0.16
##      2        -0.85  -1.39    -1.22       -0.56         1.32             0.64
##  Liveness Valence Tempo
##      0.04    0.22  0.07
##     -0.17   -0.85 -0.27
```

The values are in standard deviations: 0 is an average song, +1 is well above average.


``` r
par(mar = c(8, 4, 3, 1))
colours <- hcl.colors(k, "Dark 3")
barplot(as.matrix(profile[, SOUND]), beside = TRUE, col = colours, las = 2, ylab = "Above or below average",
        ylim = range(profile[, SOUND]) * 1.15, main = "Sound of each group")
legend("topleft", paste("Group", 1:k), fill = colours, cex = 0.8, bty = "n")
```

![plot of chunk groups-plot](figures/fig-groups-plot-1.png)

**Group 1** (about four songs in five) is louder, more energetic, more danceable and more cheerful. **Group 2** is quiet and acoustic: low energy and loudness, high acousticness and instrumentalness, and lower valence (sadder or calmer).


``` r
# the best known songs in each group
for (g in 1:k) {
  inside <- d[group == g, ]
  top <- head(inside[order(-inside$Stream), ], 6)
  cat("\nGroup", g, "\n")
  cat(sprintf("  %s - %s", top$Artists, top$Track), sep = "\n")
}
```

```
## 
## Group 1 
##   The Weeknd - Blinding Lights
##   Ed Sheeran - Shape of You
##   Post Malone - rockstar (feat. 21 Savage)
##   Swae Lee; Post Malone - Sunflower - Spider-Man: Into the Spider-Verse
##   Drake - One Dance
##   Halsey; The Chainsmokers - Closer
## 
## Group 2 
##   Lewis Capaldi - Someone You Loved
##   James Arthur - Say You Won't Let Go
##   Khalid; Billie Eilish - lovely (with Khalid)
##   Ed Sheeran - Photograph
##   Queen - Bohemian Rhapsody - Remastered 2011
##   Lady Gaga; Bradley Cooper - Shallow
```

# 6. Do Other Methods Agree?


``` r
set.seed(3)
sampled <- sample(nrow(x), 5000)
tree <- hclust(dist(x[sampled, ]), method = "ward.D2")
ward <- cutree(tree, k)
cat("Agreement of hierarchical (Ward) clustering with k-means:", round(adjusted_rand(group[sampled], ward), 2), "\n")
```

```
## Agreement of hierarchical (Ward) clustering with k-means: 0.58
```

**Density-based clustering** (DBSCAN) looks for dense regions separated by thin ones, without being told how many.


``` r
min_points <- 2 * ncol(x)
reach <- sort(kNNdist(x, k = min_points))
density <- do.call(rbind, lapply(c(0.80, 0.90, 0.95, 0.98), function(q) {
  eps <- unname(quantile(reach, q))
  found <- dbscan(x, eps = eps, minPts = min_points)$cluster
  sizes <- sort(table(found[found > 0]), decreasing = TRUE)
  data.frame(radius = round(eps, 2), groups = length(sizes), share_in_largest = round(sum(sizes[1]) / nrow(x), 3),
             share_in_second = round(if (length(sizes) > 1) sizes[[2]] / nrow(x) else 0, 3),
             share_left_out = round(mean(found == 0), 3))
}))
density
```

```
##   radius groups share_in_largest share_in_second share_left_out
## 1   1.43      2            0.937           0.002          0.061
## 2   1.63      1            0.978           0.000          0.022
## 3   1.83      1            0.991           0.000          0.009
## 4   2.09      1            0.997           0.000          0.003
```

DBSCAN finds **one cloud of songs** with a few outliers, at every radius tried: there is no thin region separating one kind of song from another. Hierarchical clustering agrees with k-means only moderately. So the two groups are a useful way to cut a continuous cloud, not two distinct kinds of song.

# 7. Do the Groups Mean Anything Outside the Audio?

Artist names and play counts were not used to make the groups, so they are a fair check.


``` r
# for artists with several songs: how often are two of their songs in the same group?
pairs_together <- function(groups) {
  t <- table(d$Artist, groups)
  n <- rowSums(t)
  sum(t * (t - 1)) / sum(n * (n - 1))
}
set.seed(2)
cat("Same artist, two songs in the same group:", round(pairs_together(group), 3), "\n")
```

```
## Same artist, two songs in the same group: 0.819
```

``` r
cat("The same if groups were handed out at random:", round(pairs_together(sample(group)), 3), "\n")
```

```
## The same if groups were handed out at random: 0.677
```


``` r
round(tapply(d$Stream, group, median, na.rm = TRUE) / 1e6, 1)
```

```
##    1    2 
## 52.4 38.5
```

The second table is the typical number of Spotify streams, in millions, for each group.

Two songs by one artist fall in the same group noticeably more often than chance, so the split does capture something real about an artist's sound. Songs in the energetic group are also typically streamed more. That is an association, not a reason to make songs louder.

# 8. Songs That Sound Alike

Groups are coarse. For a recommendation it is better to take the songs nearest to one song.


``` r
set.seed(4)
queries <- sample(nrow(d), 2000)
same_artist <- sapply(queries, function(i) mean(d$Artist[most_alike(x, i)] == d$Artist[i]))
artist_share <- as.vector(table(d$Artist)[d$Artist[queries]] - 1) / (nrow(d) - 1)
cat("Share of the 10 nearest songs that are by the same artist:", round(mean(same_artist), 3), "\n")
```

```
## Share of the 10 nearest songs that are by the same artist: 0.015
```

``` r
cat("Share expected from picking at random:", round(mean(artist_share), 4), "\n")
```

```
## Share expected from picking at random: 4e-04
```

The nearest songs are by the same artist many times more often than chance, using only nine numbers that know nothing about artists. It is still only a small share of them.

# 9. Limits

* Popular songs only, as they stood in February 2023.
* The audio features are Spotify's own estimates; how they are calculated is not published.
* "Sounds alike" here means similar in these nine numbers. It ignores melody, lyrics, language and era.
* k-means always returns groups, whether or not the data has them. Section 4 is what says how much to believe them.

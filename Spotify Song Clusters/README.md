# Do Songs Fall Into Natural Groups? (R)

Groups 18,847 popular songs by how they sound, using Spotify's audio features and no genre labels, and tests whether the groups are real. A learning project.

**[See the full report with code, results and charts](Spotify_Clustering_Analysis.md)**

## Result

**There are no clearly separate kinds of song.** The one dependable split is between two broad styles:

| | Group 1 | Group 2 |
| --- | --- | --- |
| Share of songs | 80% | 20% |
| Sound | Louder, more energetic, more danceable, more cheerful | Quiet and acoustic, calmer or sadder |
| Well known examples | Blinding Lights, Shape of You, One Dance | Someone You Loved, lovely, Photograph |
| Typical streams | 52 million | 39 million |

How much to believe it:

* **It is stable but weak.** Two halves of the data give nearly the same split (agreement 0.96), but the silhouette is only 0.28.
* **Compared with made-up data that has no groups**, the silhouette is 0.28 against 0.18. Three or more groups do little better than such data.
* **DBSCAN finds a single cloud**, and hierarchical clustering agrees only moderately (0.58).
* **It still means something.** Two songs by one artist land in the same group 82% of the time, against 68% by chance.

## Finding songs that sound alike

Of the 10 songs nearest to a song, 1.5% are by the same artist, against 0.04% by chance. That shows the audio features carry real information, and also how far they are from capturing what makes songs belong together.

```bash
Rscript similar.R "blinding lights"
Rscript similar.R "yellow" "coldplay"     # title, then optionally artist
```

## Method

* A song by several artists is listed once for each in the file, so those rows are merged. Songs with no features or no detected tempo are dropped.
* Nine features are used. The three very lopsided ones are logged, then all are put on the same scale.
* The number of groups is chosen by stability and by how much the silhouette beats a no-group copy of the data with the same distributions and correlations.

## Data

Salvatore Rastelli, [Spotify and Youtube](https://www.kaggle.com/datasets/salvatorerastelli/spotify-and-youtube) on Kaggle, listed as CC0 (public domain), collected on 7 February 2023. `songs.csv` keeps only the names, audio features and play counts; links and video descriptions are left out.

The audio features come from Spotify, whose own terms may limit reuse whatever licence the uploader chose.

## Limits

* Popular songs only, at one point in time.
* "Sounds alike" means similar in nine numbers. Melody, lyrics, language and era are ignored.

## Run it

From this folder:

```r
install.packages(c("cluster", "dbscan", "rmarkdown"))
```

Knit `Spotify_Clustering_Analysis.Rmd` in RStudio (about 6 minutes).

Written with R 4.4 and dbscan 1.2.

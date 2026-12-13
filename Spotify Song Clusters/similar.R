# List songs that sound like a given song.
#
#   Rscript similar.R "blinding lights"
#   Rscript similar.R "yellow" "coldplay"
#
# The first value is part of the song title, the second (optional) part of the artist's name.
# Run it from this folder.

source("models.R")

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop('Usage: Rscript similar.R "song title" ["artist"]', call. = FALSE)

d <- load_songs()
found <- grepl(tolower(args[1]), tolower(d$Track), fixed = TRUE)
if (length(args) > 1) found <- found & grepl(tolower(args[2]), tolower(d$Artists), fixed = TRUE)
if (!any(found)) stop("No song matches. Try fewer words.", call. = FALSE)

# among the matches, take the most played
rows <- which(found)
row <- rows[order(-d$Stream[rows])][1]
cat(sprintf("Songs that sound like: %s - %s\n\n", d$Artists[row], d$Track[row]))

near <- most_alike(sound_matrix(d), row)
cat(sprintf("%2d. %s - %s", seq_along(near), d$Artists[near], d$Track[near]), sep = "\n")

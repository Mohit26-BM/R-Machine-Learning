# Name the type of each bean in a file of measurements.
#
#   Rscript classify.R beans.csv named.csv
#
# beans.csv has the same 16 measurement columns as dry_beans.csv (a "Class" column is ignored).
# Run it from this folder, after the analysis has saved bean_model.rds.

source("models.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("Usage: Rscript classify.R beans.csv named.csv", call. = FALSE)

saved <- readRDS("bean_model.rds")
beans <- read.csv(args[1])
needed <- colnames(saved$ranges)

missing <- setdiff(needed, names(beans))
if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
values <- beans[, needed, drop = FALSE]
if (!all(sapply(values, is.numeric)) || anyNA(values)) stop("Every measurement must be a number.", call. = FALSE)

p <- saved$predict(values, probability = TRUE)
confidence <- apply(p, 1, max)
outside <- rowSums(sweep(values, 2, saved$ranges[1, ], "<") | sweep(values, 2, saved$ranges[2, ], ">")) > 0

result <- cbind(
  beans,
  predicted = colnames(p)[max.col(p)],
  probability = round(confidence, 3),
  check_by_hand = confidence < 0.9 | outside
)
write.csv(result, args[2], row.names = FALSE)
cat("Named", nrow(result), "beans with", saved$name, "->", args[2], "\n")
cat(sum(result$check_by_hand), "to check by hand (probability under 0.9, or measurements unlike any seen)\n")

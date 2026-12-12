# Rank a list of clients, most likely subscribers first.
#
#   Rscript score.R clients.csv ranked.csv
#
# clients.csv has the same columns and ";" separator as bank_marketing.csv
# ("duration" and "y" are not needed). Run it from this folder, after the analysis has saved
# bank_model.rds.

source("models.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("Usage: Rscript score.R clients.csv ranked.csv", call. = FALSE)

saved <- readRDS("bank_model.rds")
clients <- read.csv(args[1], sep = ";", stringsAsFactors = FALSE)

missing <- setdiff(FEATURES, names(clients))
if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
for (column in intersect(FEATURES, names(saved$levels))) {
  unknown <- setdiff(clients[[column]], saved$levels[[column]])
  if (length(unknown)) {
    stop("Unknown value in '", column, "': ", paste(unknown, collapse = ", "),
         ". Allowed: ", paste(saved$levels[[column]], collapse = ", "), call. = FALSE)
  }
  clients[[column]] <- factor(clients[[column]], levels = saved$levels[[column]])
}
if (anyNA(clients[, FEATURES])) stop("Some values are empty.", call. = FALSE)

score <- saved$predict(clients)
ranked <- cbind(rank = seq_along(score), score = round(sort(score, decreasing = TRUE), 4),
                clients[order(score, decreasing = TRUE), ])
write.csv(ranked, args[2], row.names = FALSE)
cat("Ranked", nrow(ranked), "clients with", saved$name, "->", args[2], "\n")
cat("The score orders clients. It is not a reliable probability.\n")

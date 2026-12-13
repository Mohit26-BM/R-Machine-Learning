# Suggest five items to add to a basket.
#
#   Rscript suggest.R "whole milk" "butter"
#   Rscript suggest.R --items            (lists the item names)
#
# Run it from this folder, after the analysis has saved suggester.rds.

source("models.R")

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop('Usage: Rscript suggest.R "item" ["item" ...]   or   Rscript suggest.R --items', call. = FALSE)

saved <- readRDS("suggester.rds")
if (identical(args, "--items")) {
  cat(sort(saved$items), sep = "\n")
  quit(save = "no")
}

basket <- tolower(args)
items <- tolower(saved$items)
unknown <- setdiff(basket, items)
if (length(unknown)) {
  close <- unlist(lapply(unknown, function(u) saved$items[agrepl(u, items, max.distance = 0.2)]))
  stop("Unknown item: ", paste(unknown, collapse = ", "),
       if (length(close)) paste0(". Did you mean: ", paste(head(close, 5), collapse = ", "), "?") else
         ". Use --items to list the names.", call. = FALSE)
}

chosen <- saved$items[match(basket, items)]
cat("Basket:", paste(chosen, collapse = ", "), "\nSuggestions:\n")
cat(sprintf("  %d. %s", 1:5, suggest(saved$score, chosen, saved$items)), sep = "\n")

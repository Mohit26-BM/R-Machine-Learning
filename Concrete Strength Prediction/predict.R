# Estimate the strength of a concrete mix with the saved model.
#
#   Rscript predict.R cement slag ash water superplasticizer coarseagg fineagg age
#   Rscript predict.R 350 0 0 175 5 1040 750 28
#
# Ingredients are in kg per cubic metre, age in days. Run it from this folder, after the
# analysis has saved strength_model.rds.

source("models.R")

values <- suppressWarnings(as.numeric(commandArgs(trailingOnly = TRUE)))
inputs <- c(INGREDIENTS, "age")
if (length(values) != length(inputs) || anyNA(values) || any(values < 0) ||
    values[length(inputs)] <= 0 || sum(values[1:3]) <= 0) {
  stop("Give ", length(inputs), " numbers (", paste(inputs, collapse = " "),
       "), with some binder and an age above 0.", call. = FALSE)
}
mix <- as.data.frame(as.list(setNames(values, inputs)))

saved <- readRDS("strength_model.rds")
estimate <- saved$predict(mix)

cat(sprintf("Estimated strength: %.1f MPa (%s)\n", estimate, saved$name))
outside <- inputs[values < saved$ranges[1, inputs] | values > saved$ranges[2, inputs]]
if (length(outside)) {
  cat("Warning: outside the range the model has seen:", paste(outside, collapse = ", "),
      "\nThe estimate may be far off.\n")
} else {
  cat(sprintf("About 9 in 10 estimates are within %.1f MPa of the measured value.\n", saved$band))
}

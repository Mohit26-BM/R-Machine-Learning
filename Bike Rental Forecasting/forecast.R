# Forecast the seven days that follow a history of daily rentals.
#
#   Rscript forecast.R                          continues day.csv
#   Rscript forecast.R day.csv 2013-01-01       the same, saying which coming days are holidays
#
# The file needs the columns dteday, cnt, holiday and hum, oldest first, one row per day,
# at least 60 days. Run it from this folder.

source("models.R")

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[1] else "day.csv"
holidays <- if (length(args) > 1) as.Date(args[-1], optional = TRUE) else as.Date(character(0))
if (anyNA(holidays)) stop("Write holidays as YYYY-MM-DD.", call. = FALSE)

history <- load_days(path)
if (nrow(history) < 60) stop("At least 60 days of history are needed.", call. = FALSE)
if (any(diff(history$date) != 1) || anyNA(history$cnt)) stop("The days must be consecutive, with no gaps.", call. = FALSE)

ahead <- data.frame(date = max(history$date) + 1:7)
ahead$holiday <- as.numeric(ahead$date %in% holidays)

# the method and range chosen by the analysis
saved <- readRDS("forecast_settings.rds")
predicted <- METHODS[[saved$method]](history, ahead)

cat("Method:", saved$method, "\n")
if (saved$method %in% c("ARIMA", "Exponential smoothing") && length(holidays)) {
  cat("Note: this method does not use holidays; they are only marked in the list.\n")
}
cat("\n")
cat(sprintf("%s %s  %6.0f   (80%% range %5.0f to %5.0f)%s",
            format(ahead$date), format(ahead$date, "%a"), predicted,
            predicted * saved$band[1], predicted * saved$band[2],
            ifelse(ahead$holiday == 1, "  holiday", "")), sep = "\n")

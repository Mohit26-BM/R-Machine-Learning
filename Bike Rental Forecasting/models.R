# Data preparation and forecasting methods, shared by the analysis and forecast.R.
#
# Every method is a function of (history, ahead):
#   history  the days up to and including the day the forecast is made, oldest first
#   ahead    the next days, with what is known about them in advance (date, holiday)
# and returns one forecast for each row of `ahead`.

suppressWarnings(suppressMessages({
  library(forecast)
  library(glmnet)
  library(randomForest)
  library(xgboost)
}))

load_days <- function(path = "day.csv") {
  d <- read.csv(path)
  d$date <- as.Date(d$dteday)
  # two recording faults: a day with no humidity at all, and one with an impossible "feels like"
  d$hum[d$hum == 0] <- median(d$hum[d$hum > 0])
  d
}

# ---- what is known about any date in advance -------------------------------------------------
calendar <- function(date, holiday) {
  weekday <- as.POSIXlt(date)$wday
  year_angle <- 2 * pi * (as.POSIXlt(date)$yday) / 365.25
  data.frame(
    weekday = weekday,
    weekend = as.numeric(weekday %in% c(0, 6)),
    holiday = holiday,
    season_sin = sin(year_angle), season_cos = cos(year_angle),
    season_sin2 = sin(2 * year_angle), season_cos2 = cos(2 * year_angle)
  )
}

# ---- simple methods --------------------------------------------------------------------------
fit_last_week <- function(history, ahead) {
  tail(history$cnt, 7)[(seq_len(nrow(ahead)) - 1) %% 7 + 1]
}

fit_recent_average <- function(history, ahead) rep(mean(tail(history$cnt, 28)), nrow(ahead))

# ---- time series methods ---------------------------------------------------------------------
weekly <- function(history) ts(history$cnt, frequency = 7)

fit_smoothing <- function(history, ahead) {
  as.numeric(forecast(ets(weekly(history)), h = nrow(ahead))$mean)
}

fit_arima <- function(history, ahead) {
  as.numeric(forecast(auto.arima(weekly(history)), h = nrow(ahead))$mean)
}

# ---- regression methods ----------------------------------------------------------------------
# Each past day becomes an example: "standing `h` days earlier, knowing what was known then".
# What is predicted is the day's rentals divided by the recent level, so that the growth of the
# service does not have to be learned (tree models cannot go beyond values they have seen).
level_at <- function(counts, origin) mean(counts[max(1, origin - 27):origin])

features <- function(history, ahead, origin, h, weather = FALSE) {
  counts <- history$cnt
  level <- level_at(counts, origin)
  target <- ahead$date
  same_weekday <- origin + h - 7 * ceiling(h / 7)          # the latest known day of that weekday
  x <- data.frame(calendar(ahead$date, ahead$holiday),
                  days_ahead = h,
                  last_week = mean(counts[(origin - 6):origin]) / level,
                  same_weekday = counts[same_weekday] / level,
                  level = level / 1000)
  if (weather) x <- data.frame(x, ahead[, c("temp", "hum", "windspeed", "weathersit")])
  x
}

examples <- function(history, weather = FALSE) {
  origins <- seq(28, nrow(history) - 1)
  rows <- lapply(origins, function(origin) {
    h <- seq_len(min(7, nrow(history) - origin))
    later <- history[origin + h, ]
    data.frame(features(history, later, origin, h, weather), ratio = later$cnt / level_at(history$cnt, origin))
  })
  do.call(rbind, rows)
}

regression <- function(learn, weather = FALSE) function(history, ahead) {
  training <- examples(history, weather)
  names_in <- setdiff(names(training), "ratio")
  predict_ratio <- learn(as.matrix(training[, names_in]), training$ratio)
  origin <- nrow(history)
  new <- features(history, ahead, origin, seq_len(nrow(ahead)), weather)
  predict_ratio(as.matrix(new[, names_in])) * level_at(history$cnt, origin)
}

learn_ridge <- function(x, y) {
  set.seed(1)
  model <- cv.glmnet(x, y, alpha = 0)
  function(new) as.numeric(predict(model, new, s = "lambda.min"))
}
learn_forest <- function(x, y) {
  set.seed(42)
  model <- randomForest(x, y, ntree = 200, nodesize = 10)
  function(new) as.numeric(predict(model, new))
}
learn_boost <- function(x, y) {
  model <- xgb.train(params = list(objective = "reg:absoluteerror", max_depth = 3, learning_rate = 0.05,
                                   subsample = 0.8, nthread = 1, seed = 42),
                     data = xgb.DMatrix(x, label = y), nrounds = 200)
  function(new) as.numeric(predict(model, new))
}

METHODS <- list(
  "Same day last week" = fit_last_week,
  "Average of last 4 weeks" = fit_recent_average,
  "Exponential smoothing" = fit_smoothing,
  "ARIMA" = fit_arima,
  "Ridge regression" = regression(learn_ridge),
  "Random forest" = regression(learn_forest),
  "XGBoost" = regression(learn_boost)
)

# Not real forecasts: they are told the weather each day actually had.
WITH_WEATHER <- list(
  "Random forest, weather known" = regression(learn_forest, weather = TRUE),
  "XGBoost, weather known" = regression(learn_boost, weather = TRUE)
)

# forecast the week that follows day number `origin`
week_after <- function(method, d, origin) {
  ahead <- d[origin + seq_len(min(7, nrow(d) - origin)), setdiff(names(d), "cnt")]
  method(d[seq_len(origin), ], ahead)
}

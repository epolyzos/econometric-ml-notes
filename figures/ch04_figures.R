##################################################
#  Figures for Chapter 4: Time Series Analysis for Forecasting
#  Econometric Methods and Machine Learning for Finance and Economics
#
#  Run with the working directory set to the folder containing this
#  script.  Figures are written to the Figures subfolder.
##################################################

# Clear workspace
rm(list = ls())

# Libraries
library(data.table)
library(dplyr)
library(tibble)
library(ggplot2)
library(patchwork)
library(forecast)

# Book figure style (local copy if present, otherwise from the repository)
if (file.exists("_book_theme.R")) {
  source("_book_theme.R")
} else {
  source("https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/figures/_book_theme.R")
}

# Load the financial time series dataset from the repository
url <- "https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/data/financial_timeseries.csv"
myData_raw <- fread(url)
myData     <- as_tibble(myData_raw)

# Single asset, ordered by date
nvda <- myData %>%
  filter(symbol == "NVDA") %>%
  arrange(date)


##################################################
#  fig:ch04_nvda_price_returns  (Sections 4.1 and 4.3)
#  NVDA closing price and daily return on a common date axis
##################################################

p_price <- ggplot(nvda, aes(x = date, y = close)) +
  geom_line(colour = book_cols[["navy"]], linewidth = book_lw[["thin"]]) +
  labs(title = panel_title("a", "Closing price"),
       x = NULL, y = "Price (USD)") +
  theme_book() +
  theme(axis.text.x = element_blank())

p_return <- ggplot(nvda, aes(x = date, y = return)) +
  geom_hline(yintercept = 0, colour = book_cols[["light"]],
             linewidth = book_lw[["thin"]]) +
  geom_line(colour = book_cols[["ink"]], linewidth = 0.2) +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("b", "Daily log return"),
       x = "Date", y = "Return") +
  theme_book()

p <- p_price / p_return
save_book_fig(p, "ch04_nvda_price_returns", height = 3.6)


##################################################
#  fig:ch04_stl_volume  (Section 4.2)
#  STL decomposition of cryptocurrency log volume with a weekly period:
#  (a) series and trend, (b) weekly seasonal component, (c) remainder
##################################################

# Select one cryptocurrency, as in Section 4.2
crypto_symbol <- myData %>%
  filter(asset_class == "Crypto") %>%
  distinct(symbol) %>%
  slice(1) %>%
  pull(symbol)

crypto_one <- myData %>%
  filter(symbol == crypto_symbol) %>%
  arrange(date)

# Weekly period (7 days) since cryptocurrencies trade every day
vol_ts  <- ts(crypto_one$log_volume, frequency = 7)
vol_stl <- stl(vol_ts, s.window = "periodic")

stl_df <- tibble(date      = as.Date(crypto_one$date),
                 weekday   = factor(weekdays(as.Date(crypto_one$date), abbreviate = TRUE),
                                    levels = c("Mon", "Tue", "Wed", "Thu",
                                               "Fri", "Sat", "Sun")),
                 observed  = as.numeric(vol_ts),
                 trend     = as.numeric(vol_stl$time.series[, "trend"]),
                 seasonal  = as.numeric(vol_stl$time.series[, "seasonal"]),
                 remainder = as.numeric(vol_stl$time.series[, "remainder"]))

# With a periodic seasonal window the weekly pattern is the same every
# week, so it can be shown once, by day of the week
weekly <- stl_df %>%
  summarise(seasonal = mean(seasonal), .by = weekday) %>%
  arrange(weekday)

p_trend <- ggplot(stl_df, aes(x = date)) +
  geom_line(aes(y = observed, colour = "Log volume", linewidth = "Log volume")) +
  geom_line(aes(y = trend, colour = "Trend", linewidth = "Trend")) +
  scale_colour_manual(values = c("Log volume" = book_cols[["light"]],
                                 "Trend" = book_cols[["navy"]])) +
  scale_linewidth_manual(values = c("Log volume" = book_lw[["thin"]],
                                    "Trend" = book_lw[["main"]]),
                         guide = "none") +
  guides(colour = guide_legend(override.aes = list(linewidth = c(book_lw[["thin"]],
                                                                 book_lw[["main"]])))) +
  labs(title = panel_title("a", paste(crypto_symbol, "log volume and trend")),
       x = NULL, y = "Log volume") +
  theme_book() +
  theme(legend.position = "inside",
        legend.position.inside = c(0.02, 0.98),
        legend.justification = c(0, 1),
        legend.direction = "vertical")

p_season <- ggplot(weekly, aes(x = weekday, y = seasonal)) +
  geom_hline(yintercept = 0, colour = book_cols[["ink"]],
             linewidth = book_lw[["thin"]]) +
  geom_col(fill = book_cols[["navy"]], width = 0.6) +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("b", "Weekly seasonal component"),
       x = NULL, y = "Effect on log volume") +
  theme_book()

p_rem <- ggplot(stl_df, aes(x = date, y = remainder)) +
  geom_hline(yintercept = 0, colour = book_cols[["light"]],
             linewidth = book_lw[["thin"]]) +
  geom_line(colour = book_cols[["ink"]], linewidth = 0.2) +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("c", "Remainder"), x = "Date", y = "Remainder") +
  theme_book()

p <- p_trend / p_season / p_rem
save_book_fig(p, "ch04_stl_volume", height = 5.0)


##################################################
#  fig:ch04_nvda_acf  (Section 4.4)
#  (a) ACF of returns, (b) PACF of returns, (c) ACF of absolute returns,
#  with the approximate 95% significance bounds
##################################################

acf_frame <- function(x, type, lag_max = 30) {
  x   <- na.omit(x)
  est <- if (type == "pacf") {
    Pacf(x, lag.max = lag_max, plot = FALSE)
  } else {
    Acf(x, lag.max = lag_max, plot = FALSE)
  }
  vals <- drop(est$acf)
  lags <- drop(est$lag)
  keep <- lags > 0
  tibble(lag = lags[keep], value = vals[keep], bound = qnorm(0.975) / sqrt(length(x)))
}

acf_panel <- function(df, title, show_x = TRUE) {
  ggplot(df, aes(x = lag, y = value)) +
    geom_hline(yintercept = 0, colour = book_cols[["ink"]],
               linewidth = book_lw[["thin"]]) +
    geom_hline(aes(yintercept = bound), linetype = "dashed",
               colour = book_cols[["mid"]], linewidth = book_lw[["thin"]]) +
    geom_hline(aes(yintercept = -bound), linetype = "dashed",
               colour = book_cols[["mid"]], linewidth = book_lw[["thin"]]) +
    geom_segment(aes(xend = lag, yend = 0), colour = book_cols[["navy"]],
                 linewidth = 0.6) +
    scale_x_continuous(breaks = seq(0, 30, by = 5)) +
    scale_y_continuous(labels = book_labels) +
    labs(title = title, x = if (show_x) "Lag (trading days)" else NULL,
         y = "Correlation") +
    theme_book()
}

p_acf  <- acf_panel(acf_frame(nvda$return, "acf"),
                    panel_title("a", "ACF of daily returns"), show_x = FALSE)
p_pacf <- acf_panel(acf_frame(nvda$return, "pacf"),
                    panel_title("b", "PACF of daily returns"), show_x = FALSE)
p_abs  <- acf_panel(acf_frame(nvda$abs_return, "acf"),
                    panel_title("c", "ACF of absolute returns"))

p <- p_acf / p_pacf / p_abs
save_book_fig(p, "ch04_nvda_acf", height = 4.8)


##################################################
#  fig:ch04_sarima_forecast  (Section 4.6)
#  Seasonal ARIMA forecast of Bitcoin log volume with 80% and 95%
#  prediction intervals; the last 120 days are shown
##################################################

# Bitcoin trades every day, so its weekly cycle has a period of seven,
# as in Section 4.6.  auto.arima() can take a minute on this series
btc <- myData %>%
  filter(symbol == "BTC-USD") %>%
  arrange(date)

vol_ts     <- ts(btc$log_volume, frequency = 7)
fit_sarima <- auto.arima(vol_ts)
fc         <- forecast(fit_sarima, h = 20)

# Calendar dates for the observed days and the forecast horizon
n_show  <- 120
hist_df <- tibble(date  = as.Date(btc$date),
                  value = btc$log_volume) %>%
  slice_tail(n = n_show)

fc_df <- tibble(date = max(hist_df$date) + seq_len(length(fc$mean)),
                mean = as.numeric(fc$mean),
                lo80 = as.numeric(fc$lower[, "80%"]),
                hi80 = as.numeric(fc$upper[, "80%"]),
                lo95 = as.numeric(fc$lower[, "95%"]),
                hi95 = as.numeric(fc$upper[, "95%"]))

# Join the forecast to the last observation so the line is continuous
fc_line <- bind_rows(tibble(date = last(hist_df$date), mean = last(hist_df$value)),
                     fc_df %>% select(date, mean))

p <- ggplot() +
  geom_ribbon(data = fc_df, aes(x = date, ymin = lo95, ymax = hi95, fill = "95% interval")) +
  geom_ribbon(data = fc_df, aes(x = date, ymin = lo80, ymax = hi80, fill = "80% interval")) +
  geom_line(data = hist_df, aes(x = date, y = value, linetype = "Observed"),
            colour = book_cols[["mid"]], linewidth = book_lw[["thin"]]) +
  geom_line(data = fc_line, aes(x = date, y = mean, linetype = "Forecast"),
            colour = book_cols[["navy"]], linewidth = book_lw[["main"]]) +
  scale_fill_manual(values = c("95% interval" = book_cols[["sand_light"]],
                               "80% interval" = book_cols[["sand"]]),
                    breaks = c("80% interval", "95% interval")) +
  scale_linetype_manual(values = c("Observed" = "solid", "Forecast" = "solid"),
                        breaks = c("Observed", "Forecast")) +
  guides(linetype = guide_legend(order = 1,
                                 override.aes = list(colour = c(book_cols[["mid"]], book_cols[["navy"]]),
                                                     linewidth = c(book_lw[["thin"]], book_lw[["main"]]))),
         fill = guide_legend(order = 2)) +
  scale_x_date(date_labels = "%b %Y") +
  labs(x = "Date", y = "Log volume") +
  theme_book()

save_book_fig(p, "ch04_sarima_forecast", height = 2.5)

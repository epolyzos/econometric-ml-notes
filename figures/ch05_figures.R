##################################################
#  Figures for Chapter 5: Causal Inference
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
library(tidysynth)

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


##################################################
#  fig:ch05_synthetic_bitcoin  (Section 5.7.2)
#  (a) Actual and synthetic Bitcoin
#  (b) Gaps for Bitcoin and for the placebo runs on each donor
##################################################

# Spot Bitcoin ETF approval, as in Section 5.4
event_date <- as.Date("2024-01-11")

# Data and model exactly as in Section 5.7.2
spy_dates <- myData %>% filter(symbol == "SPY") %>% pull(date)

sc_data <- myData %>%
  filter(date %in% spy_dates,
         date >= as.Date("2023-07-01"), date <= as.Date("2024-03-31")) %>%
  arrange(symbol, date) %>%
  mutate(cum_return = 100 * (log_price - first(log_price)), .by = symbol) %>%
  mutate(time = as.integer(factor(date))) %>%
  select(symbol, date, time, cum_return)

event_time <- sc_data %>% filter(date >= event_date) %>% pull(time) %>% min()

btc_synth <- sc_data %>%
  synthetic_control(outcome = cum_return, unit = symbol, time = time,
                    i_unit = "BTC-USD", i_time = event_time,
                    generate_placebos = TRUE) %>%
  generate_predictor(time_window = 1:(event_time - 1),
                     avg_return = mean(cum_return)) %>%
  generate_predictor(time_window = (event_time - 40):(event_time - 1),
                     recent_return = mean(cum_return)) %>%
  generate_weights(optimization_window = 1:(event_time - 1)) %>%
  generate_control()

# Map the numeric time index back to calendar dates for the axis
time_dates <- sc_data %>% distinct(time, date)

# Panel (a): actual and synthetic paths
paths <- btc_synth %>%
  grab_synthetic_control() %>%
  left_join(time_dates, by = c("time_unit" = "time")) %>%
  select(date, Actual = real_y, Synthetic = synth_y) %>%
  tidyr::pivot_longer(-date, names_to = "series", values_to = "value") %>%
  mutate(series = recode(series, Actual = "Bitcoin",
                         Synthetic = "Synthetic Bitcoin"))

p_a <- ggplot(paths, aes(x = date, y = value, linetype = series,
                         colour = series, linewidth = series)) +
  geom_vline(xintercept = event_date, linetype = "dotted",
             colour = book_cols[["mid"]], linewidth = book_lw[["thin"]]) +
  geom_line() +
  scale_colour_manual(values = c("Bitcoin" = book_cols[["navy"]],
                                 "Synthetic Bitcoin" = book_cols[["ink"]])) +
  scale_linetype_manual(values = c("Bitcoin" = "solid",
                                   "Synthetic Bitcoin" = "dashed")) +
  scale_linewidth_manual(values = c("Bitcoin" = book_lw[["main"]],
                                    "Synthetic Bitcoin" = book_lw[["main"]])) +
  scale_x_date(date_labels = "%b %Y") +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("a", "Actual and synthetic Bitcoin"),
       x = NULL, y = "Cumulative return (%)") +
  theme_book() +
  theme(legend.position = "inside",
        legend.position.inside = c(0.02, 0.98),
        legend.justification = c(0, 1),
        legend.direction = "vertical")

# Panel (b): gaps for the treated unit and for each placebo
gaps_all <- btc_synth %>%
  grab_synthetic_control(placebo = TRUE) %>%
  left_join(time_dates, by = c("time_unit" = "time")) %>%
  mutate(gap  = real_y - synth_y,
         role = ifelse(.placebo == 1, "Placebo (donor)", "Bitcoin"),
         role = factor(role, levels = c("Bitcoin", "Placebo (donor)")))

p_b <- ggplot(gaps_all, aes(x = date, y = gap, group = .id)) +
  geom_hline(yintercept = 0, colour = book_cols[["ink"]],
             linewidth = book_lw[["thin"]]) +
  geom_vline(xintercept = event_date, linetype = "dotted",
             colour = book_cols[["mid"]], linewidth = book_lw[["thin"]]) +
  geom_line(data = filter(gaps_all, role == "Placebo (donor)"),
            aes(colour = role, linewidth = role)) +
  geom_line(data = filter(gaps_all, role == "Bitcoin"),
            aes(colour = role, linewidth = role)) +
  scale_colour_manual(values = c("Bitcoin" = book_cols[["navy"]],
                                 "Placebo (donor)" = book_cols[["light"]]),
                      breaks = c("Bitcoin", "Placebo (donor)")) +
  scale_linewidth_manual(values = c("Bitcoin" = book_lw[["main"]],
                                    "Placebo (donor)" = book_lw[["thin"]]),
                         breaks = c("Bitcoin", "Placebo (donor)")) +
  scale_x_date(date_labels = "%b %Y") +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("b", "Gap between actual and synthetic paths"),
       x = "Date", y = "Gap (percentage points)") +
  theme_book() +
  theme(legend.position = "inside",
        legend.position.inside = c(0.02, 0.02),
        legend.justification = c(0, 0),
        legend.direction = "vertical")

p <- p_a / p_b
save_book_fig(p, "ch05_synthetic_bitcoin", height = 4.4)

##################################################
#  Figures for Chapter 9: Penalised Regression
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
library(tidyr)
library(ggplot2)
library(patchwork)
library(glmnet)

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
#  fig:ch09_coefficient_paths  (Section 9.6.3)
#  Ridge and LASSO coefficient paths for the same 40 predictors
##################################################

# Wide feature matrix, as in Section 9.6.1
stock_dates <- myData %>%
  filter(asset_class == "Stock") %>%
  distinct(date)

wide_returns <- myData %>%
  filter(date %in% stock_dates$date) %>%
  select(symbol, date, return) %>%
  pivot_wider(names_from = symbol, values_from = return) %>%
  arrange(date)

make_lags <- function(df, vars, lags) {
  for (v in vars) {
    for (l in lags) {
      df[[paste0(v, "_lag", l)]] <- dplyr::lag(df[[v]], l)
    }
  }
  df
}

assets    <- setdiff(names(wide_returns), "date")
wide_lags <- make_lags(wide_returns, assets, 1:5)

model_data <- wide_lags %>%
  mutate(target = lead(NVDA, 1)) %>%
  select(date, target, contains("_lag")) %>%
  filter(if_all(everything(), ~ !is.na(.)))

# Chronological split and inputs, as in Section 9.6.2
cutoff <- floor(0.7 * nrow(model_data))
train  <- model_data[1:cutoff, ]

x_train <- as.matrix(train[, setdiff(names(train), c("date", "target"))])
y_train <- train$target

# Ridge and LASSO paths, as in Section 9.6.3.  The horizontal axis is
# log(lambda) in increasing order, as in plot.glmnet(), so the penalty
# grows from left to right
ridge_fit <- glmnet(x_train, y_train, alpha = 0)
lasso_fit <- glmnet(x_train, y_train, alpha = 1)

# Coefficient paths in long form (intercept excluded)
path_frame <- function(fit, method) {
  beta <- as.matrix(fit$beta)
  as_tibble(t(beta)) %>%
    mutate(log_lambda = log(fit$lambda)) %>%
    pivot_longer(-log_lambda, names_to = "predictor", values_to = "coef") %>%
    mutate(method = method)
}

paths <- bind_rows(path_frame(ridge_fit, "Ridge"),
                   path_frame(lasso_fit, "LASSO"))

# Highlight the four predictors that survive the heaviest LASSO penalty,
# that is, those that enter the LASSO path first
entry <- path_frame(lasso_fit, "LASSO") %>%
  filter(coef != 0) %>%
  summarise(entry_lambda = max(log_lambda), .by = predictor) %>%
  arrange(desc(entry_lambda))

highlight <- head(entry$predictor, 4)

paths <- paths %>%
  mutate(group = ifelse(predictor %in% highlight, predictor, "Other"),
         group = factor(group, levels = c(highlight, "Other")))

line_types  <- setNames(c("solid", "dashed", "dotdash", "dotted", "solid"),
                        c(highlight, "Other"))
line_cols   <- setNames(c(book_cols[["navy"]], book_cols[["brown"]],
                          book_cols[["ink"]], book_cols[["navy"]],
                          book_cols[["light"]]),
                        c(highlight, "Other"))
line_widths <- setNames(c(rep(book_lw[["main"]], 4), book_lw[["thin"]]),
                        c(highlight, "Other"))

y_range <- range(paths$coef)

path_panel <- function(method_name, letter) {
  d <- filter(paths, method == method_name)
  ggplot(d, aes(x = log_lambda, y = coef, group = predictor,
                colour = group, linetype = group, linewidth = group)) +
    geom_hline(yintercept = 0, colour = book_cols[["ink"]],
               linewidth = book_lw[["thin"]]) +
    geom_line(data = filter(d, group == "Other")) +
    geom_line(data = filter(d, group != "Other")) +
    scale_colour_manual(values = line_cols, breaks = highlight) +
    scale_linetype_manual(values = line_types, breaks = highlight) +
    scale_linewidth_manual(values = line_widths, breaks = highlight) +
    scale_y_continuous(limits = y_range, labels = book_labels) +
    scale_x_continuous(labels = book_labels) +
    labs(title = panel_title(letter, method_name),
         x = expression(log(lambda)),
         y = "Coefficient") +
    theme_book()
}

p <- (path_panel("Ridge", "a") /
      path_panel("LASSO", "b")) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom") &
  guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2),
         linewidth = guide_legend(nrow = 2))

save_book_fig(p, "ch09_coefficient_paths", height = 4.4)

##################################################
#  Figures for Chapter 11: Principal Component Analysis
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
#  fig:pca-scree-plot  (Section 11.5)
#  Scree plot of the principal components of the eight asset returns
##################################################

# Wide table of returns on common trading days, as in Section 11.5
stock_dates <- myData %>%
  filter(asset_class == "Stock") %>%
  distinct(date)

returns_wide <- myData %>%
  filter(date %in% stock_dates$date) %>%
  select(symbol, date, return) %>%
  pivot_wider(names_from = symbol, values_from = return) %>%
  arrange(date) %>%
  na.omit()

ret_mat <- returns_wide %>%
  select(-date) %>%
  as.matrix()

# Principal component analysis on the standardised returns
pca_fit <- prcomp(ret_mat, scale. = TRUE)

# Variance of each component, as plotted by plot(pca_fit, type = "l")
scree <- tibble(component = seq_along(pca_fit$sdev),
                variance  = pca_fit$sdev^2)

p <- ggplot(scree, aes(x = component, y = variance)) +
  geom_line(colour = book_cols[["navy"]], linewidth = book_lw[["main"]]) +
  geom_point(shape = 21, size = 1.6, stroke = 0.5,
             colour = book_cols[["navy"]], fill = "white") +
  scale_x_continuous(breaks = scree$component) +
  labs(x = "Principal component", y = "Variance (eigenvalue)") +
  theme_book()

save_book_fig(p, "ch11_scree_plot", height = 2.4)

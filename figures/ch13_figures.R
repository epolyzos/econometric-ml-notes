##################################################
#  Figures for Chapter 13: Beyond the Basics: Tools for Productive R Research
#  Econometric Methods and Machine Learning for Finance and Economics
#
#  Run with the working directory set to the folder containing this
#  script.  Figures are written to the Figures subfolder.
#  This figure deliberately uses a ggthemes theme rather than the book
#  theme, since the section it illustrates is about ready-made themes.
##################################################

# Clear workspace
rm(list = ls())

# Libraries
library(data.table)
library(dplyr)
library(tibble)
library(ggplot2)
library(ggthemes)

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
#  fig:ch13_faceted_prices  (Sections 13.8.2 and 13.8.3)
#  Closing prices of the eight assets, one facet each with free vertical
#  scales, styled with the white variant of theme_economist()
##################################################

p <- myData %>%
  ggplot(aes(x = date, y = close)) +
  geom_line(colour = book_cols[["navy"]], linewidth = 0.3) +
  facet_wrap(~ symbol, scales = "free_y", ncol = 2) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(x = "Date", y = "Closing price (USD)") +
  theme_economist_white(base_size = 8, base_family = book_font,
                        gray_bg = FALSE) +
  theme(text         = element_text(family = book_font, size = 8),
        axis.text    = element_text(size = 6.5),
        axis.title.x = element_text(size = 8, margin = margin(t = 4)),
        axis.title.y = element_text(size = 8, margin = margin(r = 4)),
        strip.text   = element_text(size = 8, hjust = 0),
        panel.spacing = unit(6, "pt"))

save_book_fig(p, "ch13_faceted_prices", height = 4.6)

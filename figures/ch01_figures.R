##################################################
#  Figures for Chapter 1: Getting Started with R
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

# Book figure style (local copy if present, otherwise from the repository)
if (file.exists("_book_theme.R")) {
  source("_book_theme.R")
} else {
  source("https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/figures/_book_theme.R")
}

# Read the dataset from GitHub
url <- "https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/data/countries_dataset.csv"
myData_raw <- fread(url)
myData     <- as_tibble(myData_raw)


##################################################
#  fig:ch01_austria_real_gdp  (Section 1.5.4)
#  Real GDP of Austria: the first plot in the book
##################################################

p <- myData %>%
  filter(country == "Austria", !is.na(real_gdp)) %>%
  ggplot(aes(x = year, y = real_gdp / 1e9)) +
  geom_line(colour = book_cols[["navy"]], linewidth = book_lw[["main"]]) +
  labs(x = "Year",
       y = "Real GDP (billion EUR, constant prices)") +
  theme_book()

save_book_fig(p, "ch01_austria_real_gdp", height = 2.3)

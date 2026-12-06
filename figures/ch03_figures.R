##################################################
#  Figures for Chapter 3: Panel Data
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

# Load the countries dataset from the repository
url <- "https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/data/countries_dataset.csv"
myData_raw <- fread(url)
myData     <- as_tibble(myData_raw)


##################################################
#  fig:ch03_panel_coverage  (Section 3.1.2)
#  Country-year coverage of the panel used in the fixed effects models:
#  an observation is available when both real GDP and the CPI are reported
##################################################

coverage <- myData %>%
  mutate(available = !is.na(real_gdp) & !is.na(cpi)) %>%
  select(country, year, available)

# Order countries by the number of available years, most complete at the top
country_order <- coverage %>%
  summarise(n_avail = sum(available), first_avail = if (any(available)) min(year[available]) else Inf,
            .by = country) %>%
  arrange(n_avail, desc(first_avail), desc(country)) %>%
  pull(country)

coverage <- coverage %>%
  mutate(country = factor(sub(" \\(.*\\)", "", country),
                          levels = sub(" \\(.*\\)", "", country_order)),
         status  = factor(ifelse(available, "Available", "Not available"),
                          levels = c("Available", "Not available")))

p <- ggplot(coverage, aes(x = year, y = country, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = c("Available"     = book_cols[["navy"]],
                               "Not available" = book_cols[["fill"]])) +
  scale_x_continuous(breaks = seq(1970, 2025, by = 10),
                     expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = "Year", y = NULL) +
  theme_book() +
  theme(axis.text.y = element_text(size = 4.6),
        axis.ticks.y = element_blank(),
        axis.line = element_blank(),
        legend.key = element_rect(colour = book_cols[["light"]],
                                  linewidth = 0.2),
        legend.key.width = unit(10, "pt"),
        legend.key.height = unit(6, "pt"))

save_book_fig(p, "ch03_panel_coverage", height = 5.2)

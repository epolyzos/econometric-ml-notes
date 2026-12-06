##################################################
#  Figures for Chapter 2: Linear Regression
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
#  fig:ch02_growth_inflation  (Sections 2.3.6 and 2.6.4)
#  (a) Growth against inflation with the OLS line and 95% band
#  (b) Residuals against fitted values
##################################################

# Cross-section of country averages, 2000 to 2024 (as in Section 2.3.6)
cross_section <- myData %>%
  arrange(country, year) %>%
  mutate(log_gdp_pc = log(real_gdp / population),
         growth     = 100 * (log_gdp_pc - lag(log_gdp_pc)),
         inflation  = 100 * (log(cpi) - lag(log(cpi))),
         .by = country) %>%
  filter(year >= 2000, year <= 2024) %>%
  summarise(avg_growth    = mean(growth, na.rm = TRUE),
            avg_inflation = mean(inflation, na.rm = TRUE),
            n_years       = sum(!is.na(growth) & !is.na(inflation)),
            .by = country) %>%
  filter(n_years >= 20)

model <- lm(avg_growth ~ avg_inflation, data = cross_section)

cross_section <- cross_section %>%
  mutate(fitted   = fitted(model),
         residual = resid(model),
         cooks_d  = cooks.distance(model))

# Label the three most influential observations (largest Cook's distance);
# labels sit to the left of points in the right half of each panel
labelled <- cross_section %>%
  slice_max(cooks_d, n = 3) %>%
  mutate(label    = sub(" \\(.*\\)", "", country),
         hjust_a  = ifelse(avg_inflation > 8, 1, 0),
         nudge_a  = ifelse(avg_inflation > 8, -0.35, 0.35),
         hjust_b  = ifelse(fitted > 3, 1, 0),
         nudge_b  = ifelse(fitted > 3, -0.06, 0.06))

# Panel (a): scatter, OLS line and 95% confidence band
p_a <- ggplot(cross_section, aes(x = avg_inflation, y = avg_growth)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, level = 0.95,
              colour = book_cols[["navy"]], fill = book_cols[["fill"]],
              alpha = 1, linewidth = book_lw[["main"]]) +
  geom_point(shape = 21, size = 1.4, stroke = 0.3,
             colour = book_cols[["ink"]], fill = book_cols[["sage"]]) +
  geom_point(data = labelled, shape = 21, size = 1.6, stroke = 0.3,
             colour = book_cols[["ink"]], fill = book_cols[["ink"]]) +
  geom_text(data = labelled,
            aes(x = avg_inflation + nudge_a, label = label, hjust = hjust_a),
            family = book_font, size = 2.5, vjust = 0.4,
            colour = book_cols[["ink"]]) +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("a", "Average growth and average inflation"),
       x = "Average inflation (%)",
       y = "Average growth (%)") +
  theme_book()

# Panel (b): residuals against fitted values
p_b <- ggplot(cross_section, aes(x = fitted, y = residual)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = book_cols[["ink"]], linewidth = book_lw[["thin"]]) +
  geom_point(shape = 21, size = 1.4, stroke = 0.3,
             colour = book_cols[["ink"]], fill = book_cols[["sage"]]) +
  geom_point(data = labelled, shape = 21, size = 1.6, stroke = 0.3,
             colour = book_cols[["ink"]], fill = book_cols[["ink"]]) +
  geom_text(data = labelled,
            aes(x = fitted + nudge_b, label = label, hjust = hjust_b),
            family = book_font, size = 2.5, vjust = 0.4,
            colour = book_cols[["ink"]]) +
  scale_y_continuous(labels = book_labels) +
  labs(title = panel_title("b", "Residuals against fitted values"),
       x = "Fitted average growth (%)",
       y = "Residual") +
  theme_book()

p <- p_a / p_b
save_book_fig(p, "ch02_growth_inflation", height = 4.3)

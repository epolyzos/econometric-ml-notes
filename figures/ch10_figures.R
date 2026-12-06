##################################################
#  Figures for Chapter 10: Bayesian Model Averaging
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
library(BMS)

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
#  fig:ch10_bma_models  (Section 10.6.4)
#  (a) Model inclusion map: each column is a model, its width is the
#      posterior model probability and the shading gives the sign of
#      each included coefficient (the restyled image(bma_fit))
#  (b) Posterior inclusion probability of each predictor
##################################################

# Cross-section and BMA exactly as in Sections 10.6.1 to 10.6.3
growth_data <- myData %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(gdp_growth   = real_gdp / lag(real_gdp) - 1,
         inflation    = cpi / lag(cpi) - 1,
         gdp_pc       = nominal_gdp / population,
         pop_growth   = population / lag(population) - 1,
         log_gdp_pc   = log(gdp_pc)) %>%
  summarise(growth        = mean(gdp_growth, na.rm = TRUE),
            init_log_gdp  = first(na.omit(log_gdp_pc)),
            avg_inflation = mean(inflation, na.rm = TRUE),
            pop_growth    = mean(pop_growth, na.rm = TRUE),
            avg_log_gdp   = mean(log_gdp_pc, na.rm = TRUE),
            .groups = "drop") %>%
  na.omit()

bma_input <- growth_data %>%
  select(growth, init_log_gdp, avg_inflation, pop_growth, avg_log_gdp) %>%
  as.data.frame()

bma_fit <- bms(bma_input,
               mprior = "uniform",
               user.int = FALSE)

# Readable predictor names
pretty_names <- c(init_log_gdp  = "Initial log GDP per capita",
                  avg_inflation = "Average inflation",
                  pop_growth    = "Population growth",
                  avg_log_gdp   = "Average log GDP per capita")

# Posterior inclusion probabilities, ordered from highest to lowest
pip <- coef(bma_fit) %>%
  as.data.frame() %>%
  rownames_to_column("predictor") %>%
  transmute(predictor, pip = PIP) %>%
  arrange(desc(pip)) %>%
  mutate(label = factor(pretty_names[predictor],
                        levels = rev(pretty_names[predictor])))

# Model-level information: posterior model probability and coefficients
top     <- topmodels.bma(bma_fit)
pmp     <- top["PMP (Exact)", ] / sum(top["PMP (Exact)", ])
betas   <- beta.draws.bma(bma_fit)

models <- tibble(model = colnames(top), pmp = as.numeric(pmp)) %>%
  arrange(desc(pmp)) %>%
  mutate(xmax = cumsum(pmp), xmin = xmax - pmp)

cells <- as.data.frame(betas) %>%
  rownames_to_column("predictor") %>%
  pivot_longer(-predictor, names_to = "model", values_to = "beta") %>%
  inner_join(models, by = "model") %>%
  mutate(sign  = case_when(beta > 0 ~ "Positive coefficient",
                           beta < 0 ~ "Negative coefficient",
                           TRUE     ~ "Not included"),
         sign  = factor(sign, levels = c("Positive coefficient",
                                         "Negative coefficient",
                                         "Not included")),
         label = factor(pretty_names[predictor], levels = levels(pip$label)),
         y     = as.numeric(label))

p_a <- ggplot(cells) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.5, ymax = y + 0.5,
                fill = sign), colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c("Positive coefficient" = book_cols[["navy"]],
                               "Negative coefficient" = book_cols[["sand"]],
                               "Not included"         = "white"),
                    breaks = c("Positive coefficient", "Negative coefficient"),
                    drop = FALSE) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0),
                     labels = book_labels) +
  scale_y_continuous(breaks = seq_along(levels(pip$label)),
                     labels = levels(pip$label), expand = c(0, 0)) +
  labs(title = panel_title("a", "Models ranked by posterior probability"),
       x = "Cumulative posterior model probability", y = NULL) +
  theme_book() +
  theme(axis.ticks.y = element_blank(),
        legend.key = element_rect(colour = book_cols[["light"]],
                                  linewidth = 0.2))

p_b <- ggplot(pip, aes(x = pip, y = label)) +
  geom_col(fill = book_cols[["navy"]], width = 0.6) +
  geom_text(aes(label = sprintf("%.2f", pip)), hjust = -0.2,
            family = book_font, size = 2.5, colour = book_cols[["ink"]]) +
  scale_x_continuous(limits = c(0, 1.12), breaks = seq(0, 1, 0.25),
                     expand = c(0, 0), labels = book_labels) +
  labs(title = panel_title("b", "Posterior inclusion probabilities"),
       x = "Posterior inclusion probability", y = NULL) +
  theme_book() +
  theme(axis.ticks.y = element_blank())

p <- p_a / p_b
save_book_fig(p, "ch10_bma_models", height = 3.6)

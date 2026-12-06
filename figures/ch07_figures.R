##################################################
#  Figures for Chapter 7: Introduction to Machine Learning
#  Econometric Methods and Machine Learning for Finance and Economics
#
#  Run with the working directory set to the folder containing this
#  script.  Figures are written to the Figures subfolder.
##################################################

# Clear workspace
rm(list = ls())

# Libraries
library(dplyr)
library(tibble)
library(ggplot2)
library(patchwork)
library(ISLR2)
library(class)

# Book figure style (local copy if present, otherwise from the repository)
if (file.exists("_book_theme.R")) {
  source("_book_theme.R")
} else {
  source("https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/figures/_book_theme.R")
}


##################################################
#  fig:ch07_knn_default  (Sections 7.4.2 and 7.4.3)
#  (a) Observed default classes in the training sample
#  (b) k-nearest neighbours decision regions for a small k
#  (c) k-nearest neighbours decision regions for a large k
##################################################

data("Default")

default_data <- Default %>%
  mutate(default = ifelse(default == "Yes", 1, 0))

# Random split, as in Section 7.4.2
set.seed(123)
n        <- nrow(default_data)
train_id <- sample(seq_len(n), size = 0.7 * n)

# Standardise with the training means and standard deviations only,
# so that no information from the test set enters the preprocessing
raw_x  <- default_data %>% select(balance, income)
centre <- colMeans(raw_x[train_id, ])
spread <- apply(raw_x[train_id, ], 2, sd)
standardise <- function(df) {
  as.data.frame(scale(df, center = centre, scale = spread))
}

train_x <- standardise(raw_x[train_id, ])
train_y <- default_data$default[train_id]

train_plot <- raw_x[train_id, ] %>%
  mutate(class = factor(ifelse(train_y == 1, "Default", "No default"),
                        levels = c("No default", "Default"))) %>%
  arrange(class)  # draw defaulters on top

# Prediction grid in the original units, standardised with the same parameters
grid <- expand.grid(
  balance = seq(0, max(raw_x$balance), length.out = 160),
  income  = seq(0, max(raw_x$income),  length.out = 160)
)
grid_x <- standardise(grid)

knn_grid <- function(k) {
  pred <- knn(train = train_x, test = grid_x, cl = train_y, k = k)
  grid %>% mutate(pred = as.numeric(as.character(pred)))
}

k_small <- 1
k_large <- 100

# Common axis scales (balance and income in thousands of dollars)
axes <- list(
  scale_x_continuous(labels = function(v) v / 1000, expand = c(0, 0)),
  scale_y_continuous(labels = function(v) v / 1000, expand = c(0, 0)),
  labs(x = "Balance (USD 000)", y = "Income (USD 000)")
)

classes <- c("No default", "Default")
point_scales <- list(
  scale_shape_manual(values = c("No default" = 16, "Default" = 17),
                     limits = classes, drop = FALSE),
  scale_colour_manual(values = c("No default" = book_cols[["sage"]],
                                 "Default" = book_cols[["navy"]]),
                      limits = classes, drop = FALSE),
  scale_size_manual(values = c("No default" = 0.35, "Default" = 0.7),
                    limits = classes, drop = FALSE)
)

# Panel (a): observed classes
p_a <- ggplot(train_plot, aes(x = balance, y = income)) +
  geom_point(aes(shape = class, colour = class, size = class)) +
  point_scales + axes +
  labs(title = panel_title("a", "Observed classes")) +
  guides(shape = guide_legend(override.aes = list(size = c(1, 1.4)))) +
  theme_book()

# Panels (b) and (c): predicted default region and decision boundary
region_panel <- function(k, letter) {
  g <- knn_grid(k)
  ggplot(g, aes(x = balance, y = income)) +
    geom_raster(aes(fill = factor(pred, levels = c(0, 1),
                                  labels = c("Predicted no default",
                                             "Predicted default")))) +
    geom_contour(aes(z = pred), breaks = 0.5, colour = book_cols[["ink"]],
                 linewidth = book_lw[["thin"]]) +
    geom_point(data = filter(train_plot, class == "Default"),
               aes(shape = class, colour = class, size = class)) +
    scale_fill_manual(values = c("Predicted no default" = "white",
                                 "Predicted default" = book_cols[["sand_light"]]),
                      breaks = "Predicted default", drop = FALSE) +
    point_scales + axes +
    labs(title = panel_title(letter, paste0("Decision regions, k = ", k))) +
    guides(shape = "none", colour = "none", size = "none") +
    theme_book()
}

p_b <- region_panel(k_small, "b")
p_c <- region_panel(k_large, "c")

p <- (p_a | p_b | p_c) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

save_book_fig(p, "ch07_knn_default", width = "wide", height = 2.6)

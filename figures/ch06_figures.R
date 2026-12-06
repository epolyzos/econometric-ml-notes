##################################################
#  Figures for Chapter 6: Foundations of Machine Learning Practice
#  Econometric Methods and Machine Learning for Finance and Economics
#
#  Run with the working directory set to the folder containing this
#  script.  Figures are written to the Figures subfolder.
##################################################

# Clear workspace
rm(list = ls())

# Libraries
library(dplyr)
library(tidyr)
library(ggplot2)

# Book figure style (local copy if present, otherwise from the repository)
if (file.exists("_book_theme.R")) {
  source("_book_theme.R")
} else {
  source("https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/figures/_book_theme.R")
}


##################################################
#  fig:ch06_bias_variance  (Section 6.2)
#  Training and test RMSE against polynomial degree, averaged over
#  100 random training and test splits
##################################################

# Simulation exactly as in Section 6.2: one simulated sample, split
# 100 times at random into training and test sets, with the errors
# averaged across the splits
set.seed(123)

n   <- 200
x   <- runif(n, -3, 3)
y   <- sin(x) + rnorm(n, sd = 0.4)
sim <- data.frame(x, y)

degrees  <- 1:12
n_splits <- 100
train_err <- matrix(NA, nrow = n_splits, ncol = length(degrees))
test_err  <- matrix(NA, nrow = n_splits, ncol = length(degrees))

for (s in 1:n_splits) {
  train_id <- sample(seq_len(n), size = 0.7 * n)
  train    <- sim[train_id, ]
  test     <- sim[-train_id, ]

  for (d in degrees) {
    fit <- lm(y ~ poly(x, d), data = train)
    train_err[s, d] <- sqrt(mean((train$y - predict(fit, newdata = train))^2))
    test_err[s, d]  <- sqrt(mean((test$y  - predict(fit, newdata = test))^2))
  }
}

results <- data.frame(degree     = degrees,
                      train_rmse = colMeans(train_err),
                      test_rmse  = colMeans(test_err))

plot_data <- results %>%
  pivot_longer(cols = c(train_rmse, test_rmse),
               names_to = "sample", values_to = "rmse") %>%
  mutate(sample = factor(ifelse(sample == "train_rmse", "Training", "Test"),
                         levels = c("Training", "Test")))

p <- ggplot(plot_data, aes(x = degree, y = rmse, colour = sample,
                           linetype = sample, shape = sample)) +
  geom_line(linewidth = book_lw[["main"]]) +
  geom_point(size = 1.5, fill = "white", stroke = 0.5) +
  scale_colour_manual(values = c("Training" = book_cols[["mid"]],
                                 "Test" = book_cols[["navy"]])) +
  scale_linetype_manual(values = c("Training" = "dashed", "Test" = "solid")) +
  scale_shape_manual(values = c("Training" = 22, "Test" = 21)) +
  scale_x_continuous(breaks = degrees) +
  labs(x = "Polynomial degree", y = "RMSE") +
  theme_book()

save_book_fig(p, "ch06_bias_variance", height = 2.4)

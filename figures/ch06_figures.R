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
library(data.table)
library(dplyr)
library(tibble)
library(tidyr)
library(ggplot2)
library(patchwork)
library(pROC)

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


##################################################
#  fig:ch06_classification  (Sections 6.7.3 and 6.7.4)
#  (a) Confusion matrix of the simple direction rule
#  (b) ROC curve of the logistic model on the engineered features
##################################################

# Load the financial time series dataset from the repository
url <- "https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/data/financial_timeseries.csv"
myData_raw <- fread(url)
myData     <- as_tibble(myData_raw)

# Features as in Section 6.4
nvda <- myData %>%
  filter(symbol == "NVDA") %>%
  arrange(date) %>%
  mutate(return_lag1  = lag(return, 1),
         return_lag2  = lag(return, 2),
         roll_mean_10 = frollmean(return, n = 10),
         roll_sd_10   = frollapply(return, n = 10, FUN = sd))

# Panel (a): confusion matrix, as in Section 6.7.3
class_data <- nvda %>%
  mutate(up_actual = ifelse(lead(return, 1) > 0, 1, 0),
         up_pred   = ifelse(return > 0, 1, 0)) %>%
  select(up_actual, up_pred) %>%
  na.omit()

cm <- table(Predicted = class_data$up_pred,
            Actual    = class_data$up_actual)

cm_df <- as.data.frame(cm) %>%
  mutate(Actual    = factor(ifelse(Actual == 1, "Up", "Down"), levels = c("Down", "Up")),
         Predicted = factor(ifelse(Predicted == 1, "Up", "Down"), levels = c("Down", "Up")),
         text_col  = ifelse(Freq > mean(Freq), "white", book_cols[["ink"]]))

p_cm <- ggplot(cm_df, aes(x = Actual, y = Predicted, fill = Freq)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = Freq, colour = text_col), family = book_font, size = 2.8) +
  scale_fill_gradient(low = book_cols[["fill"]], high = book_cols[["navy"]],
                      guide = "none") +
  scale_colour_identity() +
  coord_equal() +
  labs(title = panel_title("a", "Confusion matrix"),
       x = "Actual direction", y = "Predicted direction") +
  theme_book() +
  theme(axis.line = element_blank(), axis.ticks = element_blank())

# Panel (b): ROC curve, as in Section 6.7.4
class_full <- nvda %>%
  mutate(up_actual = ifelse(lead(return, 1) > 0, 1, 0)) %>%
  select(up_actual, return_lag1, return_lag2,
         roll_mean_10, roll_sd_10) %>%
  na.omit()

logit   <- glm(up_actual ~ ., data = class_full, family = binomial)
prob    <- predict(logit, type = "response")
roc_obj <- roc(class_full$up_actual, prob, quiet = TRUE)

roc_df <- tibble(fpr = 1 - roc_obj$specificities,
                 tpr = roc_obj$sensitivities) %>%
  arrange(fpr, tpr)

p_roc <- ggplot(roc_df, aes(x = fpr, y = tpr)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed",
              colour = book_cols[["mid"]], linewidth = book_lw[["thin"]]) +
  geom_line(colour = book_cols[["navy"]], linewidth = book_lw[["main"]]) +
  annotate("text", x = 0.97, y = 0.05, hjust = 1, family = book_font, size = 2.6,
           label = sprintf("AUC = %.3f", as.numeric(auc(roc_obj))),
           colour = book_cols[["ink"]]) +
  coord_equal() +
  scale_x_continuous(limits = c(0, 1), expand = c(0.01, 0.01)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0.01, 0.01)) +
  labs(title = panel_title("b", "ROC curve"),
       x = "False positive rate", y = "True positive rate") +
  theme_book()

p <- p_cm | p_roc
save_book_fig(p, "ch06_classification", width = 0.8 * 6.5, height = 2.6)

##################################################
#  Figures for Chapter 8: Tree-Based Methods
#  Econometric Methods and Machine Learning for Finance and Economics
#
#  Run with the working directory set to the folder containing this
#  script.  Figures are written to the Figures subfolder.
#  The tree diagrams of Sections 8.3 and 8.4 are produced by the
#  chapter code with rpart.plot and are not restyled here.
##################################################

# Clear workspace
rm(list = ls())

# Libraries
library(dplyr)
library(tibble)
library(ggplot2)
library(ISLR2)
library(xgboost)

# Book figure style (local copy if present, otherwise from the repository)
if (file.exists("_book_theme.R")) {
  source("_book_theme.R")
} else {
  source("https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/figures/_book_theme.R")
}


##################################################
#  fig:ch08_partial_dependence  (Section 8.7)
#  Partial dependence of the predicted probability of default on
#  credit card balance, from the xgboost model of Section 8.6
##################################################

data("Default")

# Boosting model exactly as in Section 8.6
default_data <- Default %>%
  mutate(default = ifelse(default == "Yes", 1, 0))

set.seed(123)
n        <- nrow(default_data)
train_id <- sample(seq_len(n), size = 0.7 * n)
train    <- default_data[train_id, ]
test     <- default_data[-train_id, ]

x_train <- model.matrix(default ~ balance + income + student,
                        data = train)[, -1]
y_train <- train$default
dtrain  <- xgb.DMatrix(x_train, label = y_train)

params <- list(objective = "binary:logistic",
               eta       = 0.01,
               max_depth = 2)

set.seed(123)
cv <- xgb.cv(params = params, data = dtrain,
             nrounds = 2000,
             nfold = 5,
             early_stopping_rounds = 50,
             verbose = 0)
best_iter <- cv$early_stop$best_iteration

boost_fit <- xgb.train(params = params, data = dtrain,
                       nrounds = best_iter, verbose = 0)

# Partial dependence, as in Section 8.7: set every borrower's balance to
# each grid value in turn and average the predicted probabilities
balance_grid <- seq(min(train$balance), max(train$balance),
                    length.out = 200)

pd <- tibble(
  balance = balance_grid,
  prob    = sapply(balance_grid, function(b) {
    x_pd <- x_train
    x_pd[, "balance"] <- b
    mean(predict(boost_fit, newdata = x_pd))
  })
)

p <- ggplot(pd, aes(x = balance, y = prob)) +
  geom_rug(data = train, aes(x = balance), inherit.aes = FALSE,
           sides = "b", alpha = 0.15, linewidth = 0.15,
           colour = book_cols[["mid"]], length = unit(0.03, "npc")) +
  geom_line(colour = book_cols[["navy"]], linewidth = book_lw[["main"]]) +
  scale_x_continuous(labels = function(v) format(v, big.mark = ",")) +
  labs(x = "Credit card balance (USD)",
       y = "Predicted probability of default") +
  theme_book()

save_book_fig(p, "ch08_partial_dependence", height = 2.4)

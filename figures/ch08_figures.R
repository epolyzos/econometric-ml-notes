##################################################
#  Figures for Chapter 8: Tree-Based Methods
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
library(ISLR2)
library(rpart)
library(rpart.plot)
library(xgboost)

# Book figure style (local copy if present, otherwise from the repository)
if (file.exists("_book_theme.R")) {
  source("_book_theme.R")
} else {
  source("https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/figures/_book_theme.R")
}


##################################################
#  fig:default-classification-tree  (Section 8.4)
#  fig:pruned-default-classification-tree  (Section 8.4)
#  Classification trees for credit default, before and after pruning
##################################################

data("Default")

# Trees exactly as in Section 8.4
set.seed(123)
tree_fit <- rpart(default ~ balance + income + student,
                  data = Default,
                  method = "class",
                  control = rpart.control(cp = 0.001))

best_cp     <- tree_fit$cptable[which.min(tree_fit$cptable[, "xerror"]), "CP"]
tree_pruned <- prune(tree_fit, cp = best_cp)

# Box colours run from light blue-grey (no default) to sand (default);
# every box also states its class, so the colours are not needed to read it
draw_tree <- function(tree, cex = NULL) {
  function() {
    rpart.plot(tree, type = 2, extra = 104,
               box.palette = c("#DCE4EC", book_cols[["sand"]]),
               shadow.col = 0, branch.col = book_cols[["ink"]],
               split.col = book_cols[["ink"]], col = book_cols[["ink"]],
               split.font = 1, family = book_font, cex = cex,
               branch.lwd = 0.8, border.col = book_cols[["mid"]])
  }
}

save_book_base(draw_tree(tree_fit), "ch08_tree", width = "wide", height = 3.6)
save_book_base(draw_tree(tree_pruned), "ch08_tree_pruned", width = 0.75 * 6.5, height = 2.6)


##################################################
#  fig:ch08_partial_dependence  (Section 8.7)
#  Partial dependence of the predicted probability of default on
#  credit card balance, from the xgboost model of Section 8.6
##################################################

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

# =====================================================================
# KNN Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
if (!requireNamespace("FNN", quietly = TRUE)) install.packages("FNN")
suppressPackageStartupMessages(library(FNN))

data_path <- "energydata_appliances_unscaled.csv"
out_dir   <- "plots"
if (!dir.exists(out_dir)) dir.create(out_dir)
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
df <- read.csv(data_path, stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
df <- df[, !(names(df) %in% c("date", "log_appliances", "energy_level"))]

# ---- 2. Prepare the features -----------------------------------------
y <- df$appliances_energy_wh
predictors <- df[, names(df) != "appliances_energy_wh"]

# KNN needs numbers only: turn the categorical columns into 0/1 dummies
X <- model.matrix(~ ., data = predictors)[, -1]
num_cols <- names(predictors)[sapply(predictors, is.numeric)]

# ---- 3. Train / test split (80 / 20) ---------------------------------
train_idx <- sample(seq_len(nrow(X)), size = floor(0.8 * nrow(X)))
X_train <- X[train_idx, ]
X_test  <- X[-train_idx, ]
y_train <- y[train_idx]
y_test  <- y[-train_idx]

# Standardise the numeric features using the TRAINING mean and sd only
mu    <- colMeans(X_train[, num_cols])
sigma <- apply(X_train[, num_cols], 2, sd)
X_train[, num_cols] <- scale(X_train[, num_cols], center = mu, scale = sigma)
X_test[, num_cols]  <- scale(X_test[, num_cols],  center = mu, scale = sigma)

# ---- 4. Choose k with 5-fold cross-validation ------------------------
mse <- function(actual, pred) mean((actual - pred)^2)

k_values <- c(1, 3, 5, 7, 9, 11, 15, 21, 31)
folds    <- sample(rep(1:5, length.out = nrow(X_train)))

cv_mse <- sapply(k_values, function(k) {
  mean(sapply(1:5, function(f) {
    pred <- knn.reg(train = X_train[folds != f, ],
                    test  = X_train[folds == f, ],
                    y     = y_train[folds != f],
                    k     = k)$pred
    mse(y_train[folds == f], pred)
  }))
})

cv_results <- data.frame(k = k_values, MSE = cv_mse)
best_k <- k_values[which.min(cv_mse)]

# ---- 5. Final model and evaluation on the test set -------------------
pred <- knn.reg(train = X_train, test = X_test, y = y_train, k = best_k)$pred

test_mse <- mean((y_test - pred)^2)

cat("RMSE:", round(sqrt(test_mse), 2), "\n")

# ---- 6. Plots --------------------------------------------------------
png(file.path(out_dir, "knn_cv_mse.png"), width = 1200, height = 750, res = 150)
plot(cv_results$k, cv_results$MSE, type = "b", pch = 16, col = "steelblue",
     main = "KNN: cross-validation error by k",
     xlab = "k (number of neighbours)", ylab = "MSE (Wh^2)")
abline(v = best_k, col = "red", lty = 2)
invisible(dev.off())

png(file.path(out_dir, "knn_actual_vs_predicted.png"), width = 1200, height = 900, res = 150)
plot(y_test, pred, pch = 16, cex = 0.5,
     col = adjustcolor("steelblue", alpha.f = 0.25),
     main = paste("KNN regression (k =", best_k, "): actual vs predicted"),
     xlab = "Actual (Wh)", ylab = "Predicted (Wh)")
abline(0, 1, col = "red", lwd = 2)
invisible(dev.off())

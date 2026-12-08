# =====================================================================
# KNN Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
# NOTE: KNN is not in the course code, so the FNN package is used
if (!requireNamespace("FNN", quietly = TRUE)) install.packages("FNN")
suppressPackageStartupMessages(library(FNN))
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
mydata <- read.csv("energydata_appliances_unscaled.csv", stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
mydata$date <- NULL
mydata$log_appliances <- NULL
mydata$energy_level <- NULL

# ---- 2. Prepare the features -----------------------------------------
predictors <- mydata
predictors$appliances_energy_wh <- NULL

# KNN needs numbers only: turn the categorical columns into 0/1 variables
X <- model.matrix(~ ., data = predictors)[, -1]
y <- mydata$appliances_energy_wh
num_cols <- names(predictors)[sapply(predictors, is.numeric)]

# ---- 3. Train / test split (70 / 30) ---------------------------------
ind <- sample(2, nrow(mydata), prob = c(0.7, 0.3), replace = TRUE)
train.data <- mydata[ind == 1, ]
test.data  <- mydata[ind == 2, ]

X.train <- X[ind == 1, ]
X.test  <- X[ind == 2, ]
y.train <- y[ind == 1]

# Scale the numeric features using the TRAINING mean and sd only
mx   <- colMeans(X.train[, num_cols])
stdx <- apply(X.train[, num_cols], 2, sd)
X.train[, num_cols] <- scale(X.train[, num_cols], center = mx, scale = stdx)
X.test[, num_cols]  <- scale(X.test[, num_cols],  center = mx, scale = stdx)

# ---- 4. Choose k with 5-fold cross-validation ------------------------
k_values <- c(1, 3, 5, 7, 9, 11, 15, 21, 31)
folds    <- sample(rep(1:5, length.out = nrow(X.train)))
cv_rmse  <- rep(0, length(k_values))

for (i in 1:length(k_values)) {
  errors <- rep(0, 5)
  for (f in 1:5) {
    cvPred <- knn.reg(train = X.train[folds != f, ],
                      test  = X.train[folds == f, ],
                      y     = y.train[folds != f],
                      k     = k_values[i])$pred
    errors[f] <- mean((y.train[folds == f] - cvPred)^2)
  }
  cv_rmse[i] <- sqrt(mean(errors))
}
best_k <- k_values[which.min(cv_rmse)]

# ---- 5. Final model and evaluation on the test set -------------------
testPred <- knn.reg(train = X.train, test = X.test, y = y.train, k = best_k)$pred

rmse <- sqrt(mean((test.data$appliances_energy_wh - testPred)^2))
cat("RMSE:", round(rmse, 2), "\n")

# ---- 6. Plots --------------------------------------------------------
if (!dir.exists("plots")) dir.create("plots")

png("plots/knn_cv_rmse.png", width = 1200, height = 750, res = 150)
plot(k_values, cv_rmse, type = "b", pch = 16, col = "blue",
     main = "KNN: cross-validation error by k",
     xlab = "k (number of neighbours)", ylab = "RMSE (Wh)")
abline(v = best_k, col = "red", lty = 2)
invisible(dev.off())

png("plots/knn_actual_vs_predicted.png", width = 1200, height = 900, res = 150)
plot(test.data$appliances_energy_wh, testPred, col = "blue",
     main = "KNN: actual vs predicted",
     xlab = "Actual (Wh)", ylab = "Predicted (Wh)")
abline(a = 0, b = 1, col = "red", lwd = 2)
invisible(dev.off())

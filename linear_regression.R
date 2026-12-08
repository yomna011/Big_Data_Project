# =====================================================================
# Linear Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
mydata <- read.csv("energydata_appliances_unscaled.csv", stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
mydata$date <- NULL
mydata$log_appliances <- NULL
mydata$energy_level <- NULL

# Treat hour as categorical
mydata$hour <- factor(mydata$hour)

# ---- 2. Train / test split (70 / 30) ---------------------------------
ind <- sample(2, nrow(mydata), prob = c(0.7, 0.3), replace = TRUE)
train.data <- mydata[ind == 1, ]
test.data  <- mydata[ind == 2, ]

# ---- 3. Fit the model ------------------------------------------------
fit <- lm(appliances_energy_wh ~ ., data = train.data)

# ---- 4. Evaluate on the test set -------------------------------------
# Some columns are combinations of others (e.g. temp_diff), so predict()
# warns about a rank-deficient fit
testPred <- as.numeric(suppressWarnings(predict(fit, newdata = test.data)))

rmse <- sqrt(mean((test.data$appliances_energy_wh - testPred)^2))
cat("RMSE:", round(rmse, 2), "\n")

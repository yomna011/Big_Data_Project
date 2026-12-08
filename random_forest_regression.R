# =====================================================================
# Random Forest Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
# NOTE: random forest is not in the course code; ranger is a fast package for it
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger")
suppressPackageStartupMessages(library(ranger))
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
mydata <- read.csv("energydata_appliances_unscaled.csv", stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
mydata$date <- NULL
mydata$log_appliances <- NULL
mydata$energy_level <- NULL

# ---- 2. Train / test split (70 / 30) ---------------------------------
ind <- sample(2, nrow(mydata), prob = c(0.7, 0.3), replace = TRUE)
train.data <- mydata[ind == 1, ]
test.data  <- mydata[ind == 2, ]

# ---- 3. Fit the model ------------------------------------------------
rf_model <- ranger(appliances_energy_wh ~ ., data = train.data,
                   num.trees = 500, seed = 42, verbose = FALSE)

# ---- 4. Evaluate on the test set -------------------------------------
testPred <- predict(rf_model, data = test.data, verbose = FALSE)$predictions

rmse <- sqrt(mean((test.data$appliances_energy_wh - testPred)^2))
cat("RMSE:", round(rmse, 2), "\n")

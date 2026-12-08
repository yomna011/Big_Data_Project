# =====================================================================
# Random Forest Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
# ranger is a much faster implementation of random forest
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger")
suppressPackageStartupMessages(library(ranger))

data_path <- "energydata_appliances_unscaled.csv"
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
df <- read.csv(data_path, stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
df <- df[, !(names(df) %in% c("date", "log_appliances", "energy_level"))]

# ---- 2. Train / test split (80 / 20, same rows as the other models) --
train_idx <- sample(seq_len(nrow(df)), size = floor(0.8 * nrow(df)))
train <- df[train_idx, ]
test  <- df[-train_idx, ]

# ---- 3. Fit the model ------------------------------------------------
model <- ranger(appliances_energy_wh ~ ., data = train,
                num.trees = 500, seed = 42, verbose = FALSE)

# ---- 4. Evaluate on the test set -------------------------------------
pred <- predict(model, data = test, verbose = FALSE)$predictions

test_rmse <- sqrt(mean((test$appliances_energy_wh - pred)^2))
cat("RMSE:", round(test_rmse, 2), "\n")

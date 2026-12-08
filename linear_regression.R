# =====================================================================
# Linear Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
data_path <- "energydata_appliances_unscaled.csv"
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
df <- read.csv(data_path, stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
df <- df[, !(names(df) %in% c("date", "log_appliances", "energy_level"))]

# Energy use does not rise steadily with the hour, so treat hour as a category
df$hour <- factor(df$hour)

# ---- 2. Train / test split (80 / 20, same rows as the other models) --
train_idx <- sample(seq_len(nrow(df)), size = floor(0.8 * nrow(df)))
train <- df[train_idx, ]
test  <- df[-train_idx, ]

# ---- 3. Fit the model ------------------------------------------------
model <- lm(appliances_energy_wh ~ ., data = train)

# ---- 4. Evaluate on the test set -------------------------------------
# Some columns are combinations of others (e.g. temp_diff), so predict()
# warns about a rank-deficient fit. The predictions are not affected here.
pred <- suppressWarnings(predict(model, newdata = test))

test_rmse <- sqrt(mean((test$appliances_energy_wh - pred)^2))
cat("RMSE:", round(test_rmse, 2), "\n")

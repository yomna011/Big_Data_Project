# =====================================================================
# Decision Tree Regression - predict appliances_energy_wh (in Wh)
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
if (!requireNamespace("rpart", quietly = TRUE)) install.packages("rpart")
if (!requireNamespace("rpart.plot", quietly = TRUE)) install.packages("rpart.plot")
suppressPackageStartupMessages(library(rpart))
suppressPackageStartupMessages(library(rpart.plot))

data_path <- "energydata_appliances_unscaled.csv"
out_dir   <- "plots"
if (!dir.exists(out_dir)) dir.create(out_dir)
set.seed(42)

# ---- 1. Load the data ------------------------------------------------
df <- read.csv(data_path, stringsAsFactors = TRUE)

# Drop the date, and the columns computed from the target (data leakage)
df <- df[, !(names(df) %in% c("date", "log_appliances", "energy_level"))]

# ---- 2. Train / test split (80 / 20) ---------------------------------
train_idx <- sample(seq_len(nrow(df)), size = floor(0.8 * nrow(df)))
train <- df[train_idx, ]
test  <- df[-train_idx, ]

# ---- 3. Grow a large tree, then prune it -----------------------------
# Trees split on thresholds, so the features do not need to be scaled
full_tree <- rpart(appliances_energy_wh ~ ., data = train, method = "anova",
                   control = rpart.control(cp = 0.0005, minsplit = 20,
                                           maxdepth = 20, xval = 10))

# Pick the cp with the lowest cross-validation error
cp_table <- full_tree$cptable
best_cp  <- cp_table[which.min(cp_table[, "xerror"]), "CP"]

tree <- prune(full_tree, cp = best_cp)

# ---- 4. Evaluate on the test set -------------------------------------
pred <- predict(tree, newdata = test)
y_test <- test$appliances_energy_wh

test_mse <- mean((y_test - pred)^2)

cat("RMSE:", round(sqrt(test_mse), 2), "\n")

importance <- head(tree$variable.importance, 10)

# ---- 5. Plots --------------------------------------------------------
png(file.path(out_dir, "tree_cp.png"), width = 1200, height = 750, res = 150)
plotcp(full_tree)
invisible(dev.off())

# The pruned tree can be very large, so draw only the top levels
small_tree <- prune(full_tree, cp = max(best_cp, 0.01))
png(file.path(out_dir, "tree_diagram.png"), width = 1800, height = 1200, res = 150)
rpart.plot(small_tree, type = 2, extra = 101,
           main = "Decision tree (simplified view)")
invisible(dev.off())

png(file.path(out_dir, "tree_importance.png"), width = 1500, height = 900, res = 150)
par(mar = c(4.5, 15, 3, 1.5))
barplot(rev(importance), horiz = TRUE, las = 1, col = "steelblue", cex.names = 0.8,
        main = "Decision tree: variable importance", xlab = "Importance")
invisible(dev.off())

png(file.path(out_dir, "tree_actual_vs_predicted.png"), width = 1200, height = 900, res = 150)
plot(y_test, pred, pch = 16, cex = 0.5,
     col = adjustcolor("steelblue", alpha.f = 0.25),
     main = "Decision tree: actual vs predicted",
     xlab = "Actual (Wh)", ylab = "Predicted (Wh)")
abline(0, 1, col = "red", lwd = 2)
invisible(dev.off())

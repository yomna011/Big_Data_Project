# =====================================================================
# Compare all models: error metrics, confusion matrices and accuracy
# Assumes the working directory is the project folder (open project_2.Rproj).
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
if (!requireNamespace("forecast", quietly = TRUE)) install.packages("forecast")
suppressPackageStartupMessages(library(forecast))

files <- c("Linear Regression" = "linear_regression.R",
           "KNN"               = "knn_regression.R",
           "Decision Tree"     = "decision_tree_regression.R",
           "Random Forest"     = "random_forest_regression.R")

# Same energy levels as in clean_eda.R
energy_level <- function(x) {
  cut(x, breaks = c(-Inf, 50, 100, Inf), labels = c("Low", "Medium", "High"))
}

# ---- 1. Run every model and collect the results ----------------------
results <- data.frame()
tables  <- list()
preds   <- list()

for (name in names(files)) {
  run <- new.env()
  # run the model script, hiding its own RMSE line
  invisible(capture.output(source(files[[name]], local = run)))

  # the model scripts may call these test.data / testPred or test / pred
  testSet  <- if (is.null(run$test.data)) run$test else run$test.data
  testPred <- if (is.null(run$testPred)) run$pred else run$testPred
  actual   <- testSet$appliances_energy_wh
  testPred <- as.numeric(testPred)
  preds[[name]] <- data.frame(actual = actual, predicted = testPred)

  # error metrics (Lecture 9)
  err <- accuracy(testPred, actual)
  r2  <- 1 - sum((actual - testPred)^2) / sum((actual - mean(actual))^2)

  # confusion matrix and accuracy (Mining lab)
  tab <- table(Predicted = energy_level(testPred), Actual = energy_level(actual))
  tables[[name]] <- tab

  results <- rbind(results,
                   data.frame(Model    = name,
                              RMSE     = round(err[1, "RMSE"], 2),
                              MAE      = round(err[1, "MAE"], 2),
                              MAPE     = round(err[1, "MAPE"], 2),
                              R2       = round(r2, 3),
                              Accuracy = round(sum(diag(tab)) / sum(tab), 3)))
}

# ---- 2. Print the comparison -----------------------------------------
for (name in names(tables)) {
  cat("\nConfusion matrix -", name, "\n")
  print(tables[[name]])
}

cat("\n")
print(results, row.names = FALSE)

# ---- 3. One picture with all the plots -------------------------------
if (!dir.exists("plots")) dir.create("plots")

png("plots/compare_all_models.png", width = 3000, height = 2200, res = 150)
# row 1: confusion matrices, row 2: actual vs predicted, row 3: RMSE and accuracy
layout(matrix(c(1, 2, 3, 4,
                5, 6, 7, 8,
                9, 9, 10, 10), nrow = 3, byrow = TRUE))
levels_names <- c("Low", "Medium", "High")

# confusion matrices (darker cell = larger share of that actual level)
for (name in names(tables)) {
  tab   <- tables[[name]]
  share <- sweep(tab, 2, colSums(tab), "/")

  image(1:3, 1:3, t(share[3:1, ]), zlim = c(0, 1),
        col = colorRampPalette(c("white", "steelblue"))(100),
        axes = FALSE, xlab = "Actual", ylab = "Predicted",
        main = paste("Confusion matrix:", name))
  axis(1, at = 1:3, labels = levels_names)
  axis(2, at = 1:3, labels = rev(levels_names))
  box()
  for (p in 1:3) {
    for (a in 1:3) {
      text(a, 4 - p, tab[p, a], cex = 1.5)
    }
  }
}

# actual vs predicted, on the same axis limits for all models
lim <- range(unlist(preds))
for (name in names(preds)) {
  plot(preds[[name]]$actual, preds[[name]]$predicted, col = "blue",
       xlim = lim, ylim = lim, main = paste("Actual vs predicted:", name),
       xlab = "Actual (Wh)", ylab = "Predicted (Wh)")
  abline(a = 0, b = 1, col = "red", lwd = 2)
}

barplot(results$RMSE, names.arg = results$Model, col = rainbow(4),
        main = "RMSE (lower is better)", ylab = "Wh")
barplot(results$Accuracy, names.arg = results$Model, col = rainbow(4),
        main = "Accuracy (higher is better)", ylim = c(0, 1))
invisible(dev.off())

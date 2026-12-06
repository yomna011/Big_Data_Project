# =====================================================================
# Big Data Analytics (CSE 484 / 486) - Course Project
# Part: Data Cleaning, Preprocessing and EDA
# Dataset: Appliances Energy Prediction (energydata_renamed.csv)
# =====================================================================

# ---- 0. Setup --------------------------------------------------------
# Only base R is used: no external packages need to be installed.
# Put the CSV in the working directory, or change the path below
# (in RStudio: Session > Set Working Directory > To Source File Location)
data_path <- "energydata_renamed.csv"
out_dir   <- "plots"
if (!dir.exists(out_dir)) dir.create(out_dir)

# Opens a PNG file for the plot that comes next (call dev.off() after it)
open_png <- function(name, w = 8, h = 5) {
  png(file.path(out_dir, paste0(name, ".png")),
      width = w * 150, height = h * 150, res = 150)
}

# ---- 1. Load and understand the data ---------------------------------
raw <- read.csv(data_path, stringsAsFactors = FALSE)

dim(raw)          # 19735 rows, 29 columns
str(raw)
head(raw)
summary(raw)

# ---- 2. Data cleaning ------------------------------------------------
df <- raw

## 2.1 Missing values
cat("Total missing values:", sum(is.na(df)), "\n")
colSums(is.na(df))[colSums(is.na(df)) > 0]       # none expected

## 2.2 Duplicated rows
cat("Duplicated rows:", sum(duplicated(df)), "\n")
# If duplicates exist, remove them using: df <- df[!duplicated(df), ]

## 2.3 Fix data type of the date column (character -> POSIXct)
df$date <- as.POSIXct(df$date, format = "%d-%m-%Y %H:%M", tz = "UTC")
cat("Unparsed dates:", sum(is.na(df$date)), "\n")
range(df$date)

## 2.4 Check that the time series is regular (every 10 minutes)
table(as.numeric(diff(df$date), units = "mins"))  # all should be 10

## 2.5 Redundant / noise columns
# random_var_1 and random_var_2 are identical and are random noise
# (they were added by the dataset authors to test feature relevance)
cat("random_var_1 == random_var_2 ? ", all(df$random_var_1 == df$random_var_2), "\n")
cat("cor(random_var_1, appliances) = ",
    round(cor(df$random_var_1, df$appliances_energy_wh), 3), "\n")
df$random_var_1 <- NULL
df$random_var_2 <- NULL

## 2.6 Outliers in the target variable (IQR rule)
q           <- quantile(df$appliances_energy_wh, c(0.25, 0.75))
iqr         <- q[2] - q[1]
upper_fence <- q[2] + 1.5 * iqr
n_out       <- sum(df$appliances_energy_wh > upper_fence)
cat("Upper fence:", upper_fence, "| outliers:", n_out,
    sprintf("(%.1f%%)\n", 100 * n_out / nrow(df)))
# Decision: outliers are KEPT. They are real consumption spikes
# (cooking, washing machine, ...), not sensor errors. The skewness is handled
# with a log transformation instead (see 3.2).

# ---- 3. Preprocessing / feature engineering --------------------------
## 3.1 Time features
wd_num <- as.integer(format(df$date, "%u"))        # 1 = Monday, 7 = Sunday
m_num  <- as.integer(format(df$date, "%m"))        # 1 = January
df$month      <- factor(month.abb[m_num], levels = month.abb[sort(unique(m_num))])
df$weekday    <- factor(c("Monday", "Tuesday", "Wednesday", "Thursday",
                          "Friday", "Saturday", "Sunday")[wd_num],
                        levels = c("Monday", "Tuesday", "Wednesday", "Thursday",
                                   "Friday", "Saturday", "Sunday"))
df$hour       <- as.integer(format(df$date, "%H"))
df$is_weekend <- ifelse(wd_num >= 6, "Weekend", "Weekday")
df$day_period <- cut(df$hour, breaks = c(-1, 5, 11, 17, 23),
                     labels = c("Night", "Morning", "Afternoon", "Evening"))

## 3.2 Target transformation (right-skewed -> log scale)
cat("Skewness of appliances (raw):",
    round(mean((df$appliances_energy_wh - mean(df$appliances_energy_wh))^3) /
            sd(df$appliances_energy_wh)^3, 2), "\n")
df$log_appliances <- log(df$appliances_energy_wh)   # min value is 10, so log is safe

## 3.3 Categorical versions (useful for ID3 / classification / Apriori)
df$energy_level <- cut(df$appliances_energy_wh,
                       breaks = c(-Inf, 50, 100, Inf),
                       labels = c("Low", "Medium", "High"))
df$lights_on    <- factor(ifelse(df$lights_energy_wh > 0, "On", "Off"))

## 3.4 Aggregate features: indoor means and indoor-outdoor differences
temp_cols <- c("kitchen_temp_c", "living_room_temp_c", "laundry_room_temp_c",
               "office_temp_c", "bathroom_temp_c", "ironing_room_temp_c",
               "teenager_room_2_temp_c", "parents_room_temp_c")
hum_cols  <- c("kitchen_humidity_pct", "living_room_humidity_pct",
               "laundry_room_humidity_pct", "office_humidity_pct",
               "bathroom_humidity_pct", "ironing_room_humidity_pct",
               "teenager_room_2_humidity_pct", "parents_room_humidity_pct")

df$indoor_temp_mean <- rowMeans(df[, temp_cols])
df$indoor_hum_mean  <- rowMeans(df[, hum_cols])
df$temp_diff        <- df$indoor_temp_mean - df$outdoor_temp_c
df$hum_diff         <- df$indoor_hum_mean - df$outdoor_humidity_pct

## 3.5 Scaled copy of the numeric predictors (for K-means / regularised models)
num_cols <- names(df)[sapply(df, is.numeric)]
num_cols <- setdiff(num_cols, c("hour", "log_appliances"))
df_scaled <- df
df_scaled[num_cols] <- scale(df[num_cols])

## 3.6 Save the cleaned datasets for the rest of the team
write.csv(df,        "energydata_clean.csv",  row.names = FALSE)
write.csv(df_scaled, "energydata_scaled.csv", row.names = FALSE)

# ---- 4. EDA ----------------------------------------------------------

## 4.1 Distribution of the target variable
open_png("01_hist_appliances")
hist(df$appliances_energy_wh, breaks = 60, col = "steelblue", border = "white",
     main = "Distribution of appliances energy use",
     xlab = "Energy (Wh)", ylab = "Count")
dev.off()

open_png("02_hist_log_appliances")
hist(df$log_appliances, breaks = 60, col = "darkorange", border = "white",
     main = "Appliances energy use after log transform",
     xlab = "log(Energy)", ylab = "Count")
dev.off()

open_png("02b_density_log_appliances")
plot(density(df$log_appliances), col = "darkred", lwd = 2,
     main = "Density plot of log(Appliances energy)",
     xlab = "log(Energy)", ylab = "Density")
dev.off()

## 4.2 Boxplot (outliers)
open_png("03_boxplot_appliances", 5, 5)
boxplot(df$appliances_energy_wh, col = "steelblue", outline = TRUE,
        main = "Boxplot of appliances energy use", ylab = "Energy (Wh)")
dev.off()

## 4.3 Time series: daily mean consumption
daily <- aggregate(df$appliances_energy_wh, by = list(day = as.Date(df$date)), FUN = mean)
names(daily)[2] <- "mean_energy"
open_png("04_daily_timeseries", 10, 5)
plot(daily$day, daily$mean_energy, type = "l", col = "steelblue",
     main = "Daily mean appliances energy use", xlab = "Date", ylab = "Mean energy (Wh)")
lo <- loess(mean_energy ~ as.numeric(day), data = daily)
lines(daily$day, predict(lo), col = "red", lwd = 2)
dev.off()

## 4.4 Average consumption by hour of day
hourly <- aggregate(df$appliances_energy_wh, by = list(hour = df$hour), FUN = mean)
names(hourly)[2] <- "mean_energy"
open_png("05_hourly_profile", 10, 5)
plot(hourly$hour, hourly$mean_energy, type = "b", pch = 16, col = "steelblue",
     xaxt = "n", main = "Average energy use by hour of day",
     xlab = "Hour", ylab = "Mean energy (Wh)")
axis(1, at = 0:23)
dev.off()

## 4.5 Heatmap: hour x weekday (built using aggregate + reshape/matrix)
hw_agg <- aggregate(df$appliances_energy_wh,
                    by = list(weekday = df$weekday, hour = df$hour),
                    FUN = mean)
hw <- matrix(hw_agg$x,
             nrow = length(levels(df$weekday)),
             ncol = 24,
             byrow = FALSE,
             dimnames = list(levels(df$weekday), 0:23))
# Ensure exact alignment of (weekday, hour) pairs using aggregate indices
hw <- matrix(NA_real_, nrow = 7, ncol = 24,
             dimnames = list(levels(df$weekday), 0:23))
for (i in seq_len(nrow(hw_agg))) {
  r_idx <- match(as.character(hw_agg$weekday[i]), rownames(hw))
  c_idx <- match(as.character(hw_agg$hour[i]), colnames(hw))
  hw[r_idx, c_idx] <- hw_agg$x[i]
}

open_png("06_heatmap_weekday_hour", 10, 4.5)
par(mar = c(4.5, 8.5, 3.0, 1.5))
heat_cols <- colorRampPalette(c("white", "gold", "firebrick"))(100)
image(1:24, 1:7, t(hw), col = heat_cols, axes = FALSE, ylim = c(7.5, 0.5),
      xlab = "Hour", ylab = "",
      main = "Mean energy use: weekday x hour")
axis(1, at = 1:24, labels = 0:23, cex.axis = 0.8)
axis(2, at = 1:7, labels = rownames(hw), las = 2, cex.axis = 0.8)
box()
dev.off()

## 4.6 Weekday vs weekend
open_png("07_box_weekend", 6, 5)
boxplot(appliances_energy_wh ~ is_weekend, data = df, ylim = c(0, 300),
        col = rainbow(2),
        main = "Energy use: weekday vs weekend (y-axis capped at 300)",
        xlab = "", ylab = "Energy (Wh)")
dev.off()

## 4.7 By month
open_png("08_box_month", 8, 5)
boxplot(appliances_energy_wh ~ month, data = df, ylim = c(0, 300),
        col = rainbow(length(unique(df$month))),
        main = "Energy use by month (y-axis capped at 300)",
        xlab = "", ylab = "Energy (Wh)")
dev.off()

## 4.7b By period of the day
open_png("09_box_day_period", 7, 5)
boxplot(appliances_energy_wh ~ day_period, data = df, ylim = c(0, 300),
        col = rainbow(nlevels(df$day_period)),
        main = "Energy use by period of day (y-axis capped at 300)",
        xlab = "", ylab = "Energy (Wh)")
dev.off()

open_png("09b_box_log_day_period", 8, 5)
boxplot(log_appliances ~ day_period, data = df,
        col = c("lightblue", "lightyellow", "lightgreen", "plum"),
        main = "Log(Appliances energy) across periods of day",
        xlab = "Day period", ylab = "log(Energy)")
dev.off()

open_png("09c_barplot_energy_level", 6.5, 5)
barplot(table(df$energy_level),
        col = c("lightgreen", "gold", "tomato"),
        main = "Record counts by appliances energy level",
        xlab = "Energy level", ylab = "Number of records")
dev.off()
## 4.7d Mean appliances energy across periods of day (bar chart)
period_agg <- aggregate(df$appliances_energy_wh,
                        by = list(day_period = df$day_period),
                        FUN = mean)
names(period_agg)[2] <- "mean_energy"

open_png("09d_barplot_day_period", 7.5, 5)
barplot(period_agg$mean_energy,
        names.arg = period_agg$day_period,
        col = c("slategray", "gold", "coral", "steelblue"),
        main = "Mean appliances energy by period of day",
        xlab = "Day period",
        ylab = "Mean energy (Wh)")
dev.off()

## 4.8 Correlation matrix
cor_vars <- df[, num_cols]
cmat <- cor(cor_vars)
n <- ncol(cmat)
open_png("10_corrplot", 9.3, 9.3)
par(mar = c(11, 11, 3.2, 1.0))
cor_cols <- colorRampPalette(c("firebrick", "white", "steelblue"))(201)
cmat_show <- cmat
cmat_show[lower.tri(cmat_show)] <- NA       # upper triangle only, like corrplot(type = "upper")
image(1:n, 1:n, t(cmat_show), col = cor_cols, zlim = c(-1, 1), axes = FALSE,
      xlab = "", ylab = "", ylim = c(n + 0.5, 0.5),
      main = "Correlation matrix")
axis(1, at = 1:n, labels = colnames(cmat), las = 2, cex.axis = 0.55)
axis(2, at = 1:n, labels = rownames(cmat), las = 2, cex.axis = 0.55)
box()
dev.off()

# Correlation of every variable with the target
target_cor <- sort(cmat[, "appliances_energy_wh"], decreasing = TRUE)
print(round(target_cor, 3))

cor_df <- data.frame(variable = names(target_cor), r = as.numeric(target_cor))
cor_df <- cor_df[cor_df$variable != "appliances_energy_wh", ]
open_png("11_cor_with_target", 8, 8)
par(mar = c(4.5, 19, 3.0, 1.5))
dotchart(rev(cor_df$r), labels = rev(cor_df$variable),
         pch = 16, cex = 0.9, pt.cex = 0.9, lcolor = "grey85",
         color = ifelse(rev(cor_df$r) > 0, "firebrick", "steelblue"),
         xlab = "Pearson r",
         main = "Correlation with appliances energy use")
abline(v = 0, col = "grey40", lty = 2)
dev.off()

## 4.9 Scatter plots for the strongest predictors
open_png("12_scatter_lights")
plot(df$lights_energy_wh, df$appliances_energy_wh, pch = 16, cex = 0.5,
     col = adjustcolor("steelblue", alpha.f = 0.15),
     main = "Lights vs appliances energy",
     xlab = "Lights (Wh)", ylab = "Appliances (Wh)")
abline(lm(appliances_energy_wh ~ lights_energy_wh, data = df), col = "red", lwd = 2)
dev.off()

open_png("13_scatter_living_temp")
plot(df$living_room_temp_c, df$appliances_energy_wh, pch = 16, cex = 0.5,
     col = adjustcolor("steelblue", alpha.f = 0.10),
     main = "Living room temperature vs appliances energy",
     xlab = "Temperature (C)", ylab = "Appliances (Wh)")
abline(lm(appliances_energy_wh ~ living_room_temp_c, data = df), col = "red", lwd = 2)
dev.off()

open_png("14_scatter_outdoor_humidity")
plot(df$outdoor_humidity_pct, df$appliances_energy_wh, pch = 16, cex = 0.5,
     col = adjustcolor("steelblue", alpha.f = 0.10),
     main = "Outdoor humidity vs appliances energy",
     xlab = "Humidity (%)", ylab = "Appliances (Wh)")
abline(lm(appliances_energy_wh ~ outdoor_humidity_pct, data = df), col = "red", lwd = 2)
dev.off()

## 4.10 Lights usage vs appliances
open_png("15_box_lights", 6, 5)
boxplot(appliances_energy_wh ~ lights_on, data = df, ylim = c(0, 300),
        col = rainbow(2),
        main = "Appliances energy when lights are on/off (y-axis capped at 300)",
        xlab = "Lights", ylab = "Appliances (Wh)")
dev.off()

## 4.11 Distributions of the indoor temperature / humidity sensors
open_png("16_box_indoor_temps", 8, 5)
par(mar = c(4.5, 15, 3.0, 1.5))
boxplot(df[, temp_cols], horizontal = TRUE, las = 1,
        col = rainbow(length(temp_cols)), cex.axis = 0.8,
        main = "Indoor temperature by room", xlab = "Temperature (C)")
dev.off()

open_png("17_box_humidity", 8, 6)
par(mar = c(4.5, 17, 3.0, 1.5))
boxplot(df[, hum_cols], horizontal = TRUE, las = 1,
        col = rainbow(length(hum_cols)), cex.axis = 0.8,
        main = "Humidity by sensor", xlab = "Humidity (%)")
dev.off()

## 4.12 Indoor vs outdoor temperature & humidity
open_png("18_indoor_vs_outdoor")
plot(df$outdoor_temp_c, df$indoor_temp_mean, pch = 16, cex = 0.5,
     col = adjustcolor("steelblue", alpha.f = 0.10),
     main = "Outdoor vs mean indoor temperature",
     xlab = "Outdoor temp (C)", ylab = "Mean indoor temp (C)")
abline(lm(indoor_temp_mean ~ outdoor_temp_c, data = df), col = "red", lwd = 2)
dev.off()

open_png("18b_indoor_vs_outdoor_humidity")
plot(df$outdoor_humidity_pct, df$indoor_hum_mean, pch = 16, cex = 0.5,
     col = adjustcolor("dodgerblue", alpha.f = 0.10),
     main = "Outdoor vs mean indoor humidity",
     xlab = "Outdoor humidity (%)", ylab = "Mean indoor humidity (%)")
abline(lm(indoor_hum_mean ~ outdoor_humidity_pct, data = df), col = "red", lwd = 2)
dev.off()

## 4.13 Pairwise scatterplot matrix of key variables
key_vars <- c("appliances_energy_wh", "lights_energy_wh", "indoor_temp_mean",
              "outdoor_temp_c", "outdoor_humidity_pct", "temp_diff")
set.seed(42)
sample_idx <- sample(1:nrow(df), 2000)

open_png("19_pairwise_key_vars", 9.5, 9.5)
plot(df[sample_idx, key_vars],
     pch = 16, cex = 0.4,
     col = adjustcolor("steelblue", alpha.f = 0.35),
     main = "Pairwise relationships among key energy and environment variables")
dev.off()

# ---- 5. Quick numeric summaries to quote in the report ---------------
cat("\nMean energy by weekend/weekday:\n")
print(aggregate(df$appliances_energy_wh, by = list(is_weekend = df$is_weekend), FUN = mean))

cat("\nMedian energy by weekend/weekday:\n")
print(aggregate(df$appliances_energy_wh, by = list(is_weekend = df$is_weekend), FUN = median))

cat("\nMean energy by period of day:\n")
print(aggregate(df$appliances_energy_wh, by = list(day_period = df$day_period), FUN = mean))

cat("\nMedian energy by period of day:\n")
print(aggregate(df$appliances_energy_wh, by = list(day_period = df$day_period), FUN = median))

cat("\nMean log(appliances) by period of day:\n")
print(aggregate(df$log_appliances, by = list(day_period = df$day_period), FUN = mean))

cat("\nShare of records per energy level:\n")
print(round(prop.table(table(df$energy_level)), 3))

cat("\nShare of records with lights off:\n")
print(round(mean(df$lights_energy_wh == 0), 3))
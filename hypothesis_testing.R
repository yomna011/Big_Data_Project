# =====================================================================
# Hypothesis Testing - Appliances Energy Prediction
# Course: Big Data Analytics (CSE 484/486)
# Tests (from Lec 6): Welch t-test, Wilcoxon Rank Sum, ANOVA + Tukey HSD,
#                     Kruskal-Wallis (non-parametric confirmation)
# =====================================================================

# ---------- 0) Load data ----------
# Put the CSV in the same folder as this script (or in the RStudio project folder)
df <- read.csv("energydata_appliances_unscaled.csv")

df$is_weekend <- factor(df$is_weekend)
df$day_period <- factor(df$day_period,
                        levels = c("Night", "Morning", "Afternoon", "Evening"))
df$lights_on  <- factor(df$lights_on)

# NOTE: use appliances_energy_wh (original Wh units).
# The other numeric columns are standardized (z-scores), so their group
# means are not interpretable as real units.

dir.create("plots", showWarnings = FALSE)

# ---------- 1) Check assumptions (normality) ----------
png("plots/hist_appliances.png", 800, 500)
hist(df$appliances_energy_wh, breaks = 50, col = "lightblue",
     main = "Distribution of Appliances Energy", xlab = "Energy (Wh)")
dev.off()

png("plots/qqplot_appliances.png", 600, 600)
qqnorm(df$appliances_energy_wh, main = "Normal Q-Q Plot: Appliances Energy")
qqline(df$appliances_energy_wh, col = "red")
dev.off()

set.seed(1)
shapiro.test(sample(df$appliances_energy_wh, 5000))  # Shapiro limit = 5000 obs
# p < 0.05  => NOT normal (right-skewed) => Wilcoxon / Kruskal are used as confirmation

# =====================================================================
# TEST 1: Weekday vs Weekend
# Study question: does appliance energy consumption differ between
#                 weekdays and weekends?
# H0: mean(Weekday) = mean(Weekend)
# H1: mean(Weekday) != mean(Weekend)
# =====================================================================
tapply(df$appliances_energy_wh, df$is_weekend, mean)
tapply(df$appliances_energy_wh, df$is_weekend, median)
table(df$is_weekend)

# Welch t-test (does not assume equal variances)
t.test(appliances_energy_wh ~ is_weekend, data = df, var.equal = FALSE)

# Wilcoxon rank sum (non-parametric, no normality assumption)
wilcox.test(appliances_energy_wh ~ is_weekend, data = df)

png("plots/boxplot_weekend.png", 700, 500)
boxplot(appliances_energy_wh ~ is_weekend, data = df, outline = FALSE,
        col = c("lightblue", "salmon"),
        main = "Appliances Energy: Weekday vs Weekend",
        xlab = "Day type", ylab = "Energy (Wh)")
dev.off()

# =====================================================================
# TEST 2: Energy consumption across day periods
# Study question: does energy consumption differ between Night, Morning,
#                 Afternoon and Evening?
# H0: all four period means are equal
# H1: at least one period mean is different
# =====================================================================
tapply(df$appliances_energy_wh, df$day_period, mean)
tapply(df$appliances_energy_wh, df$day_period, median)

# One-way ANOVA
model <- aov(appliances_energy_wh ~ day_period, data = df)
summary(model)

# Post-hoc: where exactly are the differences?
tuk <- TukeyHSD(model)
tuk

# Kruskal-Wallis (non-parametric confirmation)
kruskal.test(appliances_energy_wh ~ day_period, data = df)

png("plots/boxplot_day_period.png", 800, 500)
boxplot(appliances_energy_wh ~ day_period, data = df, outline = FALSE,
        col = c("steelblue", "khaki", "orange", "tomato"),
        main = "Appliances Energy by Day Period",
        xlab = "Day period", ylab = "Energy (Wh)")
dev.off()

png("plots/tukey_day_period.png", 800, 500)
par(mar = c(5, 12, 4, 2))
plot(tuk, las = 1)
dev.off()

# =====================================================================
# (Optional) TEST 3: Lights On vs Off
# H0: mean(lights Off) = mean(lights On);  H1: they differ
# =====================================================================
# t.test(appliances_energy_wh ~ lights_on, data = df, var.equal = FALSE)
# wilcox.test(appliances_energy_wh ~ lights_on, data = df)

# ---------- Decision rule ----------
# p < 0.05  -> reject H0 (significant difference)
# p > 0.05  -> do NOT reject H0 (not enough evidence of a difference)

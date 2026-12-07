graphics.off()  # close leftover png devices so the plots go to the Plots pane
d <- read.csv("F:\\basil\\Uni\\Fall 26\\BigData\\Project\\Big_Data_Project\\energydata_scaled.csv",
              stringsAsFactors = TRUE)
d$date <- as.POSIXct(as.character(d$date), tz = "UTC", format = "%Y-%m-%d %H:%M:%S")

# keep text columns in a sensible order rather than alphabetical
in_order <- function(x, lv) factor(x, levels = c(intersect(lv, levels(x)), setdiff(levels(x), lv)))
d$month <- in_order(d$month, month.abb)
d$weekday <- in_order(d$weekday, c("Monday", "Tuesday", "Wednesday", "Thursday",
                                   "Friday", "Saturday", "Sunday"))
d$energy_level <- in_order(d$energy_level, c("Low", "Medium", "High"))

others <- setdiff(names(d), "appliances_energy_wh")

# 6 panels per page; use the arrows in the Plots pane to move between pages
old <- par(mfrow = c(2, 3), mar = c(4, 4, 2, 1))
for (col in others) {
  x <- d[[col]]
  if (is.factor(x)) {
    # text columns are shown as boxplots
    boxplot(d$appliances_energy_wh ~ x, main = col, xlab = col,
            ylab = "appliances (scaled)", col = "steelblue", cex = 0.4)
  } else {
    plot(x, d$appliances_energy_wh, pch = 16, cex = 0.4,
         col = adjustcolor("steelblue", alpha.f = 0.25),
         main = col, xlab = col, ylab = "appliances (scaled)")
  }
}
par(old)

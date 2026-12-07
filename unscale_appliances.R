# Put appliances_energy_wh back into Wh; every other column stays as it is.
# Assumes the working directory is the project folder (open project_2.Rproj).
clean  <- read.csv("energydata_clean.csv")
scaled <- read.csv("energydata_scaled.csv")
stopifnot(nrow(clean) == nrow(scaled), identical(clean$date, scaled$date))

# clean_eda.R used scale(), so: original = scaled * sd + mean
m <- mean(clean$appliances_energy_wh)
s <- sd(clean$appliances_energy_wh)
unscaled <- scaled$appliances_energy_wh * s + m

# check against the original values before saving
stopifnot(isTRUE(all.equal(unscaled, as.numeric(clean$appliances_energy_wh))))
scaled$appliances_energy_wh <- round(unscaled, 6)  # drop floating-point noise

write.csv(scaled, "energydata_appliances_unscaled.csv", row.names = FALSE)
cat("mean:", m, " sd:", s, "\n")
print(summary(scaled$appliances_energy_wh))

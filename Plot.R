install.packages("ggplot2")

library(ggplot2)

df <- read.csv("F:/basil/Uni/Fall 26/BigData/Project/Big_Data_Project/energydata_appliances_unscaled.csv")


ggplot(df, aes(x = 0, y = appliances_energy_wh)) +
  geom_jitter(width = 0.2, alpha = 0.2, size = 0.8, color = "steelblue") +
  labs(title = "Appliances energy (scaled)",
       x = NULL, y = "appliances_energy_wh (z-score)") +
  theme_minimal() +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
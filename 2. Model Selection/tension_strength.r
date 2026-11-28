library(dplyr)
library(Matrix)
library(MASS)
library(ggplot2)

df <- read.csv('data.csv')
intercept <- c(1)
honeycomb <- as.numeric(df$infill_pattern == 'honeycomb')
abs <- as.numeric(df$material == 'abs')

df <- df |> 
  select(-material, -infill_pattern, -fan_speed) |>
  mutate('intercept' = intercept, 'honeycomb' = honeycomb, "abs" = abs) 

# Full Model:
tension_strenght_full <- lm(tension_strenght ~ layer_height + wall_thickness + infill_density + 
    nozzle_temperature + bed_temperature + print_speed + honeycomb + abs, data = df)

# Backward Selection
step_backward <- stepAIC(tension_strenght_full, direction = "backward")

# Reduced Model
tens_reduced <- lm(tension_strenght ~ layer_height + wall_thickness + infill_density + 
    nozzle_temperature + bed_temperature + abs, data = df)
summary(tens_reduced)

# Residual Analysis for Reduced Model
tens_red_resid <- resid(tens_reduced)
hist(tens_red_resid, xlab = "residuals", 
    main = paste("Residuals for the Reduced Tension Strength Model"),
  breaks = c(-10, -7.5, -5, -2.5, 0, 2.5, 5, 7.5, 10, 12.5, 15))
qqnorm(tens_red_resid, main = "Normal Q-Q Plot for Tension Strength Residuals", pch = 19, col = "blue")
qqline(tens_red_resid, col = "red", lwd = 2)

plot(tens_reduced, which = 1)   # residuals vs. fitted values
plot(tens_reduced, which = 3)   # scale-location plot
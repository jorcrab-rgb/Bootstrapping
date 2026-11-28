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
# I had a suspicion that print_speed might have an interaction effect, so I checked it with the other predictors
roughness_full <- lm(roughness ~ layer_height:print_speed + layer_height + wall_thickness + wall_thickness:print_speed + infill_density + infill_density:print_speed + 
    nozzle_temperature:print_speed + nozzle_temperature + bed_temperature + bed_temperature:print_speed + print_speed + honeycomb + honeycomb:print_speed + abs + abs:print_speed, data = df)

# Backward Selection
step_backward <- stepAIC(roughness_full, direction = "backward")

# Reduced Model
rough_reduced <- lm(roughness ~ layer_height + nozzle_temperature + bed_temperature + 
    print_speed + abs + layer_height:print_speed + nozzle_temperature:print_speed, data = df)
summary(rough_reduced)

# Residual Analysis for Reduced Model
rough_resid <- resid(rough_reduced)
range(rough_resid)
hist(rough_resid, xlab = "residuals", 
    main = paste("Residuals for the Reduced Roughness Model"),
  breaks = c(-70, -60, -50, -40, -30, -20, -10, 0, 10, 20, 30, 40, 50, 60, 70, 80))
qqnorm(rough_resid, main = "Normal Q-Q Plot for Roughness Residuals", pch = 19, col = "blue")
qqline(rough_resid, col = "red", lwd = 2)

plot(rough_reduced, which = 1)   # residuals vs. fitted values
plot(rough_reduced, which = 3)   # scale-location plot
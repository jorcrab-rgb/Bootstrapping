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
elongation_full <- lm(elongation ~ layer_height + wall_thickness + infill_density + 
    nozzle_temperature + bed_temperature + print_speed + honeycomb + abs, data = df)

# Backward Selection
step_backward <- stepAIC(elongation_full, direction = "backward")

# Reduced Model
elongation_reduced <- lm(elongation ~ layer_height + infill_density + nozzle_temperature + bed_temperature + print_speed + abs, data  = df)
summary(elongation_reduced)

# Residual Analysis for Reduced Model
elong_red_resid <- resid(elongation_reduced)
hist(elong_red_resid, xlab = "residuals", 
    main = paste("Residuals for the Reduced Elongation Model"), 
  breaks = c(-1.25, -1, -0.75, -0.5, -0.25, 0, 0.25, 0.5, 0.75, 1))
qqnorm(elong_red_resid, main = "Normal Q-Q Plot for Elongation Residuals (reduced)", pch = 19, col = "blue")
qqline(elong_red_resid, col = "red", lwd = 2)

plot(elongation_reduced, which = 1)   # residuals vs. fitted values
plot(elongation_reduced, which = 3)   # scale-location plot

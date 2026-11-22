library(dplyr)
library(Matrix)

df <- read.csv('data.csv')
intercept <- c(1)
honeycomb <- as.numeric(df$infill_pattern == 'honeycomb')
abs <- as.numeric(df$material == 'abs')

df <- df |> 
  select(-material, -infill_pattern, -fan_speed) |>
  mutate('intercept' = intercept, 'honeycomb' = honeycomb, "abs" = abs) 

# So it is full rank
qr(df)$rank
length(df)
cor(df)

# Initial Linear Models (residual analysis and model summaries)

lm1 <- lm(elongation ~ layer_height + wall_thickness + infill_density + 
    nozzle_temperature + bed_temperature + print_speed + honeycomb + abs, data = df)
resid1 <- resid(lm1)
hist(resid1, xlab = "residuals", 
    main = paste("Histogram of residuals for the initial elongation model"))
qqnorm(resid1, main = "Normal Q-Q Plot for Elongation Residuals", pch = 19, col = "blue")
qqline(resid1, col = "red", lwd = 2)
summary(lm1)

lm2 <- lm(tension_strenght ~ layer_height + wall_thickness + infill_density + 
    nozzle_temperature + bed_temperature + print_speed + honeycomb + abs, data = df)
resid2 <- resid(lm2)
hist(resid2, xlab = "residuals", 
    main = paste("Histogram of residuals for the initial tension strength model"))
qqnorm(resid2, main = "Normal Q-Q Plot for Tension Strength Residuals", pch = 19, col = "blue")
qqline(resid2, col = "red", lwd = 2)
summary(lm2)

lm3 <- lm(roughness ~ layer_height + wall_thickness + infill_density + 
    nozzle_temperature + bed_temperature + print_speed + honeycomb + abs, data = df)
resid3 <- resid(lm3)
hist(resid3, xlab = "residuals", 
    main = paste("Histogram of residuals for the initial roughness model"))
qqnorm(resid3, main = "Normal Q-Q Plot for Roughness Residuals", pch = 19, col = "blue")
qqline(resid3, col = "red", lwd = 2)
summary(lm3)

# ____________________________________________
# Let's plot predictor vs response (elongation)
# Results: 
# Layer Height - visible trend
# Wall Thickness - maybe a little? 
# Infill Density - funnel shape
# Nozzle Temp - visible negative trend
# Bed Temp - Slight / Funnel
# Print Speed - Potential (small visible trend)
# Infill Pattern - No visible trend
# Material - No visible trend
 
plot(df$layer_height, df$elongation, xlab = "Layer Height (mm)", ylab = "Elongation (%)")
plot(df$wall_thickness, df$elongation, xlab = "Wall Thickness (mm)", ylab = "Elongation (%)")
plot(df$infill_density, df$elongation, xlab = "Infill Density (%)", ylab = "Elongation (%)")
plot(df$nozzle_temperature, df$elongation, xlab = "Nozzle Temperature (Cº)", ylab = "Elongation (%)")
plot(df$bed_temperature, df$elongation, xlab = "Bed Temperature (Cº)", ylab = "Elongation (%)")
plot(df$print_speed, df$elongation, xlab = "Print Speed (mm/s)", ylab = "Elongation (%)")
plot(df$honeycomb, df$elongation, xlab = "Honeycomb Infill Pattern (binary)", ylab = "Elongation (%)")
plot(df$abs, df$elongation, xlab = "Abs Material (binary)", ylab = "Elongation (%)")
# _____________________________________

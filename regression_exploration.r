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


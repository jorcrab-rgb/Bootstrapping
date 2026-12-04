# Nonparametric Bootstrap Tolerance Intervals for Roughness
### --- REDUCED MODEL --- ###
# Fit the reduced roughness model
rough_reduced <- lm(
  roughness ~ layer_height + nozzle_temperature + bed_temperature +
    print_speed + abs + layer_height:print_speed +
    nozzle_temperature:print_speed,
  data = df
)

### --- NONPARAMETRIC TOLERANCE INTERVALS --- ###
# Calculate tolerance intervals for both materials
set.seed(573)

rough_nonparametric <- nonparametric_ti(
  model = rough_reduced,
  data = df,
  newdata = means_combined,
  B = B,
  P = P,
  alpha = c(alpha_95, alpha_90)
)
print(rough_nonparametric$intervals)
# Results (95% population coverage):
# ABS 95% confidence: (120.847, 262.039)
# ABS 90% confidence: (123.921, 258.965)
# PLA 95% confidence: (75.037, 216.209)
# PLA 90% confidence: (78.111, 213.135)

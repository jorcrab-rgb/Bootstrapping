# Nonparametric Bootstrap Tolerance Intervals for Tension Strength
### --- REDUCED MODEL --- ###
# Fit the reduced tension strength model
tens_reduced <- lm(
  tension_strenght ~ layer_height + wall_thickness +
    infill_density + nozzle_temperature + bed_temperature + abs,
  data = df
)

### --- NONPARAMETRIC TOLERANCE INTERVALS --- ###
# Calculate tolerance intervals for both materials
set.seed(573)

tension_nonparametric <- nonparametric_ti(
  model = tens_reduced,
  data = df,
  newdata = means_combined,
  B = B,
  P = P,
  alpha = c(alpha_95, alpha_90)
)
print(tension_nonparametric$intervals)
# Results (95% population coverage):
# ABS, 95% confidence: (5.166231, 29.884560)
# ABS, 90% confidence: (5.697558, 29.353230)
# PLA, 95% confidence: (10.294299, 35.017450)
# PLA, 90% confidence: (10.825729, 34.486020)

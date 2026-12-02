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
# ABS, 95% confidence: (5.141334, 29.888588)
# ABS, 90% confidence: (5.673282, 29.356640)
# PLA, 95% confidence: (10.314008, 35.037878)
# PLA, 90% confidence: (10.845453, 34.506432)

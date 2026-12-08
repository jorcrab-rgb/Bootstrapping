# Parametric Bootstrap Tolerance Intervals for Tension Strength
### --- REDUCED MODEL --- ###
# Fit the reduced tension strength model
tens_reduced <- lm(
  tension_strenght ~ layer_height + wall_thickness +
    infill_density + nozzle_temperature + bed_temperature + abs,
  data = df
)

### --- PARAMETRIC TOLERANCE INTERVALS --- ###
# Calculate tolerance intervals for both materials
tension_parametric <- parametric_ti(
  model = tens_reduced,
  data = df,
  newdata = means_combined,
  B = B,
  P = P,
  alpha = c(alpha_95, alpha_90)
)
print(tension_parametric$intervals)
# Results (95% population coverage):
# ABS, 95% confidence: (4.188766, 30.83121)
# ABS, 90% confidence: (4.761451, 30.25852)
# PLA, 95% confidence: (9.302555, 35.95847)
# PLA, 90% confidence: (9.875531, 35.38549)

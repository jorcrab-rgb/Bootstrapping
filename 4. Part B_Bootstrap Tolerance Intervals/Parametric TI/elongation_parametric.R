# Parametric Bootstrap Tolerance Intervals for Elongation
### --- REDUCED MODEL --- ###
# Fit the reduced elongation model
elongation_reduced <- lm(
  elongation ~ layer_height + infill_density +
    nozzle_temperature + bed_temperature + print_speed + abs,
  data = df
)

### --- PARAMETRIC TOLERANCE INTERVALS --- ###
# Calculate tolerance intervals for both materials
elongation_parametric <- parametric_ti(
  model = elongation_reduced,
  data = df,
  newdata = means_combined,
  B = B,
  P = P,
  alpha = c(alpha_95, alpha_90)
)
print(elongation_parametric$intervals)
# Results (95% population coverage):
# ABS 95% confidence: (0.2564670, 2.469870)
# ABS 90% confidence: (0.3040446, 2.422292)
# PLA 95% confidence: (0.8719517, 3.086473)
# PLA 90% confidence: (0.9195533, 3.038871)

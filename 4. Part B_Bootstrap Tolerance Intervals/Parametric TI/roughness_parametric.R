# Parametric Bootstrap Tolerance Intervals for Roughness
### --- REDUCED MODEL --- ###
# Fit the reduced roughness model
rough_reduced <- lm(
  roughness ~ layer_height + nozzle_temperature + bed_temperature +
    print_speed + abs + layer_height:print_speed +
    nozzle_temperature:print_speed,
  data = df
)

### --- PARAMETRIC TOLERANCE INTERVALS --- ###
# Calculate tolerance intervals for both materials
rough_parametric <- parametric_ti(
  model = rough_reduced,
  data = df,
  newdata = means_combined,
  B = B,
  P = P,
  alpha = c(alpha_95, alpha_90)
)
print(rough_parametric$intervals)
# Results (95% population coverage):
# ABS 95% confidence: (114.23984, 268.3959)
# ABS 90% confidence: (117.59666, 265.0391)
# PLA 95% confidence: (68.48025, 222.7216)
# PLA 90% confidence: (71.83893, 219.3629)

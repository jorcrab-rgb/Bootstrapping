# Nonparametric Bootstrap Tolerance Intervals for Elongation
### --- REDUCED MODEL --- ###
# Fit the reduced elongation model
elongation_reduced <- lm(
  elongation ~ layer_height + infill_density +
    nozzle_temperature + bed_temperature + print_speed + abs,
  data = df
)

### --- NONPARAMETRIC TOLERANCE INTERVALS --- ###
# Calculate tolerance intervals for both materials
elongation_nonparametric <- nonparametric_ti(
  model = elongation_reduced,
  data = df,
  newdata = means_combined,
  B = B,
  P = P,
  alpha = c(alpha_95, alpha_90)
)
print(elongation_nonparametric$intervals)
# Results (95% population coverage):
# ABS 95% confidence: (0.335334, 2.391241)
# ABS 90% confidence: (0.379526, 2.347049)
# PLA 95% confidence: (0.950124, 3.007203)
# PLA 90% confidence: (0.994342, 2.962986)

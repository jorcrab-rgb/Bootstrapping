# Parametric bootstrap tolerance intervals calculation

# Data and function source
source("4. Part B_Bootstrap Tolerance Intervals/Parametric TI/parametric_settings.R")
source("4. Part B_Bootstrap Tolerance Intervals/Parametric TI/parametric_function.R")

# Roughness model bootstrap
set.seed(573)
source("4. Part B_Bootstrap Tolerance Intervals/Parametric TI/roughness_parametric.R")

# Tension strength model bootstrap
set.seed(573)
source("4. Part B_Bootstrap Tolerance Intervals/Parametric TI/tension_strength_parametric.R")

# Elongation model bootstrap
set.seed(573)
source("4. Part B_Bootstrap Tolerance Intervals/Parametric TI/elongation_parametric.R")


# Combine data and print
all_parametric_intervals <- rbind(
  cbind(Response = "Roughness", rough_parametric$intervals),
  cbind(Response = "Tension Strength", tension_parametric$intervals),
  cbind(Response = "Elongation", elongation_parametric$intervals)
)

print(all_parametric_intervals)

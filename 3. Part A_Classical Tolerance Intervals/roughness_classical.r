# Classical Tolerance Intervals
# Note on interpretation of the output (from the documentation):
# The output will have one row for each observation as well as any new levels of predictor(s) 
# which the user has specified through the new.x argument.

# P is the coverage: the proportion of the population (prints at that setting) the interval should contain.
# 1 − α is the confidence that the interval really achieves that coverage. 

# run settings.r before this file !!!

library(tolerance)
library(dplyr)

roughness_lm <- lm(roughness ~ layer_height + nozzle_temperature + bed_temperature + 
    print_speed + abs + layer_height:print_speed + nozzle_temperature:print_speed, data = df)
summary(roughness_lm)



### ------ Classical Tolerance Interval I (means, material = abs) ------ ###

# construct new.x
roughness_means_abs <- data.frame("layer_height" = lh_bar_abs, "nozzle_temperature" = nt_bar_abs,
  'bed_temperature'= bt_bar_abs, "print_speed" = ps_bar_abs, "abs" = c(1))

# tolerance interval 1-α = 0.95
roughness_ti_i_95 <- regtol.int(roughness_lm, new.x = roughness_means_abs, alpha = 0.05, 
  P = 0.95, side = 2)
roughness_ti_i_95
# Result: y_hat: 191.38490    lower_ti: 113.928193     upper_ti: 268.84161

# tolerance interval 1-α = 0.90
roughness_ti_i_90 <- regtol.int(roughness_lm, new.x = roughness_means_abs, alpha = 0.10, 
  P = 0.95, side = 2)
roughness_ti_i_90
# Result: y_hat: 191.38490    lower_ti: 117.301505     upper_ti: 265.46830



### ------ Classical Tolerance Interval II (means, material = pla) ------ ###

# construct new.x
roughness_means_pla <- data.frame("layer_height" = lh_bar_pla, "nozzle_temperature" = nt_bar_pla,
  'bed_temperature'= bt_bar_pla, "print_speed" = ps_bar_pla, "abs" = c(0))

# tolerance interval 1-α = 0.95
roughness_ti_ii_95 <- regtol.int(roughness_lm, new.x = roughness_means_pla, alpha = 0.05, 
  P = 0.95, side = 2)
roughness_ti_ii_95
# Result: y_hat: 145.66490     lower_ti: 68.208193     upper_ti: 223.12161

# tolerance interval 1-α = 0.90
roughness_ti_ii_90 <- regtol.int(roughness_lm, new.x = roughness_means_pla, alpha = 0.10, 
  P = 0.95, side = 2)
roughness_ti_ii_90
# Result: y_hat: 145.66490     lower_ti: 71.581505     upper_ti: 219.74830
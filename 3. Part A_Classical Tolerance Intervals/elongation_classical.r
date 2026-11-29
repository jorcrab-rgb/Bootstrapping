# Reduced Model# Classical Tolerance Intervals
# Note on interpretation of the output (from the documentation):
# The output will have one row for each observation as well as any new levels of predictor(s) 
# which the user has specified through the new.x argument.

# P is the coverage: the proportion of the population (prints at that setting) the interval should contain.
# 1 − α is the confidence that the interval really achieves that coverage. 

# run settings.r before this file !!!

library(tolerance)
library(dplyr)

elongation_lm <- lm(elongation ~ layer_height + infill_density + nozzle_temperature 
  + bed_temperature + print_speed + abs, data  = df)


### ------ Classical Tolerance Interval I (means, material = abs) ------ ###

# construct new.x
elongation_means_abs <- data.frame("layer_height" = lh_bar_abs, "nozzle_temperature" = nt_bar_abs,
  'bed_temperature'= bt_bar_abs, "print_speed" = ps_bar_abs, "infill_density" = id_bar_abs, "abs" = c(1))

# tolerance interval 1-α = 0.95
elongation_ti_i_95 <- regtol.int(elongation_lm, new.x = elongation_means_abs, alpha = 0.05, 
  P = 0.95, side = 2)
elongation_ti_i_95
# Result: y_hat: 1.3640000    lower_ti: 0.25173818      upper_ti: 2.476262

# tolerance interval 1-α = 0.90
elongation_ti_i_90 <- regtol.int(elongation_lm, new.x = elongation_means_abs, alpha = 0.10, 
  P = 0.95, side = 2)
elongation_ti_i_90
# Result: y_hat: 1.3640000   lower_ti: 0.299554860      upper_ti: 2.428445




### ------ Classical Tolerance Interval II (means, material = pla) ------ ###

# construct new.x
elongation_means_pla <- data.frame("layer_height" = lh_bar_pla, "nozzle_temperature" = nt_bar_pla,
  'bed_temperature'= bt_bar_pla, "print_speed" = ps_bar_pla, "infill_density" = id_bar_pla, "abs" = c(0))

# tolerance interval 1-α = 0.95
elongation_ti_ii_95 <- regtol.int(elongation_lm, new.x = elongation_means_pla, alpha = 0.05, 
  P = 0.95, side = 2)
elongation_ti_ii_95
# Result: y_hat: 1.9800000    lower_ti: 0.86773818      upper_ti: 3.092262

# tolerance interval 1-α = 0.90
elongation_ti_ii_90 <- regtol.int(elongation_lm, new.x = elongation_means_pla, alpha = 0.10, 
  P = 0.95, side = 2)
elongation_ti_ii_90
# Result: y_hat: 1.9800000   lower_ti: 0.915554860      upper_ti: 3.044445
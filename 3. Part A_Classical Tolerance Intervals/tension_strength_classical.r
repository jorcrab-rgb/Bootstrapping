# Reduced Model# Classical Tolerance Intervals
# Note on interpretation of the output (from the documentation):
# The output will have one row for each observation as well as any new levels of predictor(s) 
# which the user has specified through the new.x argument.

# P is the coverage: the proportion of the population (prints at that setting) the interval should contain.
# 1 − α is the confidence that the interval really achieves that coverage. 

# run settings.r before this file !!!

library(tolerance)
library(dplyr)

tension_strength_lm <- lm(tension_strenght ~ layer_height + wall_thickness + infill_density + 
  nozzle_temperature + bed_temperature + abs, data = df)



### ------ Classical Tolerance Interval I (means, material = abs) ------ ###

# construct new.x
tension_strength_means_abs <- data.frame("layer_height" = lh_bar_abs, "wall_thickness" = wt_bar_abs,
  "infill_density" = id_bar_abs, "nozzle_temperature" = nt_bar_abs, "bed_temperature"= bt_bar_abs, 
  "abs" = c(1))

# tolerance interval 1-α = 0.95
tension_strength_ti_i_95 <- regtol.int(tension_strength_lm, new.x = tension_strength_means_abs, alpha = 0.05, 
  P = 0.95, side = 2)
tension_strength_ti_i_95
# Result: y_hat: 17.520000     lower_ti: 4.1244080      upper_ti: 30.91559

# tolerance interval 1-α = 0.90
tension_strength_ti_i_90 <- regtol.int(tension_strength_lm, new.x = tension_strength_means_abs, alpha = 0.10, 
  P = 0.95, side = 2)
tension_strength_ti_i_90
# Result: y_hat: 17.520000     lower_ti: 4.7002910      uppwer_ti: 30.33971




### ------ Classical Tolerance Interval II (means, material = pla) ------ ###

# construct new.x
tension_strength_means_pla <- data.frame("layer_height" = lh_bar_pla, "wall_thickness" = wt_bar_pla,
  "infill_density" = id_bar_pla, "nozzle_temperature" = nt_bar_pla, "bed_temperature"= bt_bar_pla, 
  "abs" = c(0))

# tolerance interval 1-α = 0.95
tension_strength_ti_ii_95 <- regtol.int(tension_strength_lm, new.x = tension_strength_means_pla, alpha = 0.05, 
  P = 0.95, side = 2)
tension_strength_ti_ii_95
# Result: y_hat: y_hat: 22.640000     lower_ti: 9.2444080      upper_ti: 36.03559

# tolerance interval 1-α = 0.90
tension_strength_ti_ii_95 <- regtol.int(tension_strength_lm, new.x = tension_strength_means_pla, alpha = 0.10, 
  P = 0.95, side = 2)
tension_strength_ti_ii_95
# Result: y_hat: y_hat: 22.640000     lower_ti: 9.8202910      upper_ti: 35.45971
library(tolerance)
library(dplyr)

### ------ Roughness Model ------ ###

roughness_lm <- lm(roughness ~ layer_height + nozzle_temperature + bed_temperature + 
    print_speed + abs + layer_height:print_speed + nozzle_temperature:print_speed, data = df)
summary(roughness_lm)
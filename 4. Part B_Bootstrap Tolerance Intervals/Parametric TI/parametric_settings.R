# Data preprocessing and predictor settings
library(dplyr)

### --- DATA FRAME SET UP --- ###
df <- read.csv("data.csv")

intercept <- c(1)
honeycomb <- as.numeric(df$infill_pattern == "honeycomb")
abs <- as.numeric(df$material == "abs")

df <- df |>
  select(-material, -infill_pattern, -fan_speed) |>
  mutate(intercept = intercept,
         honeycomb = honeycomb,
         abs = abs)

### --- MEAN PREDICTOR VALUES BY MATERIAL --- ###
means_by_material <- df |>
  group_by(abs) |>
  summarise(
    lh_bar = mean(layer_height),
    wt_bar = mean(wall_thickness),
    nt_bar = mean(nozzle_temperature),
    bt_bar = mean(bed_temperature),
    ps_bar = mean(print_speed),
    id_bar = mean(infill_density)
  )
print(means_by_material)

### --- ABS PREDICTOR SETTINGS --- ###
means_abs <- data.frame(
  layer_height = means_by_material$lh_bar[means_by_material$abs == 1],
  wall_thickness = means_by_material$wt_bar[means_by_material$abs == 1],
  nozzle_temperature = means_by_material$nt_bar[means_by_material$abs == 1],
  bed_temperature = means_by_material$bt_bar[means_by_material$abs == 1],
  print_speed = means_by_material$ps_bar[means_by_material$abs == 1],
  infill_density = means_by_material$id_bar[means_by_material$abs == 1],
  abs = 1
)

### --- PLA PREDICTOR SETTINGS --- ###
means_pla <- data.frame(
  layer_height = means_by_material$lh_bar[means_by_material$abs == 0],
  wall_thickness = means_by_material$wt_bar[means_by_material$abs == 0],
  nozzle_temperature = means_by_material$nt_bar[means_by_material$abs == 0],
  bed_temperature = means_by_material$bt_bar[means_by_material$abs == 0],
  print_speed = means_by_material$ps_bar[means_by_material$abs == 0],
  infill_density = means_by_material$id_bar[means_by_material$abs == 0],
  abs = 0
)

# Combine predictor settings for both materials
means_combined <- rbind(means_abs, means_pla)
print(means_combined)

### --- TOLERANCE INTERVAL PARAMETERS --- ###
# Population coverage
P <- 0.95

# Significance levels for 95% and 90% confidence
alpha_95 <- 0.05
alpha_90 <- 0.10

### ------ BOOTSTRAP PARAMETERS --- ###
set.seed(573)
B <- 5000

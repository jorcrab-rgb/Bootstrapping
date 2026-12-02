# Choosing Settings for Tolerance Intervals

### ------ DATA FRAME SET UP ------ ###
library(tolerance)
library(dplyr)

df <- read.csv('data.csv')
intercept <- c(1)
honeycomb <- as.numeric(df$infill_pattern == 'honeycomb')
abs <- as.numeric(df$material == 'abs')

df <- df |> 
  select(-material, -infill_pattern, -fan_speed) |>
  mutate('intercept' = intercept, 'honeycomb' = honeycomb, "abs" = abs) 

# Settings that already exist:
# ------------------------------------------------------------------------------------
# layer_height: Layer Height (mm), 5 levels: 0.02 0.06 0.10 0.15 0.20
# wall_thickness: Wall Thickness (mm), 10 levels: 1 2 3 4 5 6 7 8 9 10
# infill_density: Occupancy rate (%), 9 levels: 10 20 30 40 50 60 70 80 90
# infill_pattern: Occupancy Pattern, 2 settings: "grid" or "honeycomb"
# nozzle_temperature: Nozzle Temperature (◦C), 9 levels: 200 205 210 215 220 225 230 240 250
# bed_temperature: Bed Temperature (◦C), 5 levels: 60 65 70 75 80
# print_speed: Printing speed (mm/s), 3 levels: 40, 60, 120
# material: Material, 2 types: acrylonitrile butadiene styrene ["abs"] or polylactic acid ["pla"]
# fan_speed: Nozzle fan rate (%), 5 levels: 0 25 50 75 100
# -------------------------------------------------------------------------------------

# Since material is binary, let's look at each mean w/ regard to each material, in case materials
# are typically run at different settings

means_by_material <- df |>
  group_by(material) |>
  summarise(lh_bar = mean(layer_height),
    nt_bar = mean(nozzle_temperature),
    bt_bar = mean(bed_temperature),
    ps_bar = mean(print_speed),
    id_bar = mean(infill_density),
    wall_thickness = mean(wall_thickness)
  )

means_by_material

# Layer Height
lh_bar_abs <- means_by_material[[2]][1]
lh_bar_pla <- means_by_material[[2]][2]

# Nozzle Temperature
nt_bar_abs <- means_by_material[[3]][1]
nt_bar_pla <- means_by_material[[3]][2]

# Bed Temperature
bt_bar_abs <- means_by_material[[4]][1]
bt_bar_pla <- means_by_material[[4]][2]

# Print Speed
ps_bar_abs <- means_by_material[[5]][1]
ps_bar_pla <- means_by_material[[5]][2]

# Infill Density
id_bar_abs <- means_by_material[[6]][1]
id_bar_pla <- means_by_material[[6]][2]

# Wall Thickness
wt_bar_abs <- means_by_material[[7]][1]
wt_bar_pla <- means_by_material[[7]][2]
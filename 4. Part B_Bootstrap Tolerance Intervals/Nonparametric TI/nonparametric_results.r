# Nonparametric Bootstrap Results
### --- RESIDUAL SD COMPARISON --- ###
# Compare original and bootstrap residual SDs
sd_comparison <- data.frame(
  Response = c("Roughness", "Elongation", "Tension Strength"),
  Original_SD = c(
    sigma(rough_reduced),
    sigma(elongation_reduced),
    sigma(tens_reduced)
  ),
  Bootstrap_SD = c(
    mean(rough_nonparametric$Sstar),
    mean(elongation_nonparametric$Sstar),
    mean(tension_nonparametric$Sstar)
  )
)

# Calculate percent change in residual SD
sd_comparison$Percent_Change <- 100 *
  (sd_comparison$Bootstrap_SD - sd_comparison$Original_SD) /
  sd_comparison$Original_SD

print(sd_comparison)

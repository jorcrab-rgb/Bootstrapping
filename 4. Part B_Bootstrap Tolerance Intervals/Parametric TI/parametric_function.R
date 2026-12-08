

# Parametric Bootstrap Tolerance Intervals
# Based on Abdel-Karim (2023), Section 3.1
# Equations (3.1)-(3.7), pp. 145-146

parametric_ti <- function(model, data, newdata,
                             B = 5000, P = 0.95,
                             alpha = c(0.05, 0.10)) {
  
  # Original regression quantities
  yhat <- fitted(model)
  r <- resid(model)
  n <- length(r)
  df_resid <- df.residual(model)
  response <- all.vars(formula(model))[1]
  
  # Storage for bootstrap predictions and residual SDs
  yhatstar <- matrix(0, nrow = B, ncol = nrow(newdata))
  Sstar <- rep(0, B)
  
  # Simulate parametric normal errors and refit the model B times
  for (j in 1:B) {
    s_hat <- sqrt(sum(r^2) / df_resid)
    rstar <- rnorm(n, mean = 0, sd = s_hat)
    ystar <- yhat + rstar
    datastar <- data
    datastar[[response]] <- ystar
    modelstar <- lm(formula(model), data = datastar)
    
    # Bootstrap predictions and residual SDs
    yhatstar[j, ] <- predict(modelstar, newdata = newdata)
    Sstar[j] <- sqrt(sum(resid(modelstar)^2) / df_resid)
  }
  
  # Mean predictions, standard errors, and mean residual SD
  yhatbar <- colMeans(yhatstar)       # Equation 3.2
  SE <- apply(yhatstar, 2, sd)        # Equation 3.3
  Sbar <- mean(Sstar)                 # Equation 3.5
  
  # Effective sample size (Equation 3.7)
  N_eff <- (Sbar / SE)^2
  inv_N_eff <- 1 / N_eff
  
  # Calculate tolerance intervals for both confidence levels
  results <- data.frame()
  
  for (a in alpha) {
    
    # Tolerance factor (Equation 3.6)
    K <- sqrt(
      df_resid * qchisq(P, df = 1, ncp = inv_N_eff) /
        qchisq(a, df = df_resid)
    )
    
    # Tolerance interval bounds (Equation 3.4)
    lower <- yhatbar - K * Sbar
    upper <- yhatbar + K * Sbar
    
    results <- rbind(results, data.frame(
      Material = ifelse(newdata$abs == 1, "ABS", "PLA"),
      Coverage = P,
      Confidence = 1 - a,
      yhat = predict(model, newdata = newdata),
      yhatbar = yhatbar,
      SE = SE,
      Sbar = Sbar,
      N_eff = N_eff,
      K = K,
      Lower = lower,
      Upper = upper,
      Width = upper - lower
    ))
  }
  
  rownames(results) <- NULL
  
  result <- list(
    intervals = results,
    yhatstar = yhatstar,
    Sstar = Sstar
  )
  return(result)
}

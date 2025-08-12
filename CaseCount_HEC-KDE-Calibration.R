# === Step 1: Load your data ===
data <- read.csv("C:/Users/HP-15FC/Desktop/new R/CaseCount2013_2017_2010_2015.csv")

# === Step 2: Fit the original model ===
model <- lm(HECCases ~ KDEPredictedImpact, data = data)
summary(model)

# === Step 3: Diagnostic plots for outliers ===
par(mfrow = c(2, 2))
plot(model)  # Check residuals, leverage, Cook's distance

# === Step 4: Log transform HEC cases (handle skew) ===
model_log <- lm(log(HECCases + 1) ~ KDEPredictedImpact, data = data)
summary(model_log)

# === Step 5: Log-log model (if KDE is skewed too) ===
model_loglog <- lm(log(HECCases + 1) ~ log(KDEPredictedImpact + 1), data = data)
summary(model_loglog)

# === Step 6: Visual Comparison Plots ===
par(mfrow = c(1, 3))
plot(data$KDEPredictedImpact, data$HECCases,
     main = "Original",
     xlab = "KDE Predicted Impact", ylab = "HEC Cases", pch = 19)

plot(data$KDEPredictedImpact, log(data$HECCases + 1),
     main = "Log(HEC Cases)",
     xlab = "KDE Predicted Impact", ylab = "log(HEC Cases)", pch = 19)



#BELOW DAH DAPAT m&C and proceed with calculations to gain HEC case



# === Function to predict HEC cases from KDEPredictedImpact ===

predict_HECCases <- function(KDEPredictedImpact) {
  # Coefficients from your calibrated log model
  slope <- 0.9219
  intercept <- 4.8885
  
  # Apply the log-based formula
  log_cases <- slope * KDEPredictedImpact + intercept
  estimated_cases <- exp(log_cases) - 1
  
  return(round(estimated_cases, 2))
}

# === Example usage ===

# Test with a KDEPredictedImpact value
input_KDEPredictedImpact <- -1.45
predicted_cases <- predict_HECCases(input_KDEPredictedImpact)

cat("Estimated HEC cases for KDEPredictedImpact of", input_KDEPredictedImpact, ":", predicted_cases, "\n")


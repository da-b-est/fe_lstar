#Financial Econometrics
#R Codes for Specifying and Estimating the LSTAR-ARIMA Model

library(readr)
fe_data <- read_csv("/Users/dianniadreiestrada/Desktop/FE/fe_data.csv")
View(fe_data)

setwd("/Users/dianniadreiestrada/Desktop/FE")

library(dplyr)
library(psych)
library(ggplot2)
library(tidyr)
library(tseries)
library(plotly)
library(MASS)
library(tsDyn)
library(dynlm)
library(forecast)
library(lmtest)

# Rename variables
names(fe_data)
fe_data <- setNames(fe_data, c("Export", "Import", "GDP", "Exchange"))

# Check the updated column names
colnames(fe_data)

# Perform the ADF Test
Export <- fe_data$Export
adf_test_exp <- adf.test(fe_data$Export)

# Perform differencing and add new columns
d_Export <- c(diff(fe_data$Export))   # Add NA at the beginning
adf_test_dexp <- adf.test(fe_data_d$d_Export)

#Conclusion: The initial variables are integrated at order 1.
# ----

#Plots

# Summary statistics for Export
# ----
mean_export <- 8.58
sd_export <- 0.26
median_export <- 8.61
min_export <- 7.91
max_export <- 9.17

# Generate x values and density for the Export variable
x <- seq(mean_export - 4 * sd_export, mean_export + 4 * sd_export, length.out = 200)
y <- dnorm(x, mean = mean_export, sd = sd_export)

# Save plot as PNG
png("bell_curve_export.png", width = 800, height = 600)

# Plot Export bell curve
plot(x, y, type = "l", lwd = 3, col = "blue", 
     main = "Bell Curve for Export", 
     xlab = "Export", ylab = "Density", cex.main = 1.5, cex.lab = 1.2)
abline(v = mean_export, col = "darkgreen", lty = 2, lwd = 3)  # Mean
abline(v = median_export, col = "purple", lty = 2, lwd = 3)   # Median
abline(v = min_export, col = "red", lty = 2, lwd = 3)         # Min
abline(v = max_export, col = "red", lty = 2, lwd = 3)         # Max

# Add legend
legend("topright", legend = c("Mean", "Median", "Min/Max"),
       col = c("darkgreen", "purple", "red"), lty = 2, lwd = 3)

dev.off()


# Assuming you have your export data in a vector called export_data
export_data <- rnorm(364, mean = 8.58, sd = 0.26) # Example data; replace with your actual data

# Generate kernel density estimation for Export
kde_export <- density(export_data)

# Save plot as PNG
png("kernel_density_export.png", width = 800, height = 600)

# Plot Kernel Density for Export
plot(kde_export, main = "Kernel Density for Export", 
     xlab = "Export", ylab = "Density", lwd = 3, col = "blue", cex.main = 1.5, cex.lab = 1.2)
abline(v = mean(export_data), col = "darkgreen", lty = 2, lwd = 3)  # Mean
abline(v = median(export_data), col = "purple", lty = 2, lwd = 3)   # Median
abline(v = min(export_data), col = "red", lty = 2, lwd = 3)         # Min
abline(v = max(export_data), col = "red", lty = 2, lwd = 3)         # Max

# Add legend
legend("topright", legend = c("Mean", "Median", "Min/Max"),
       col = c("darkgreen", "purple", "red"), lty = 2, lwd = 3)

# Close the device
dev.off()



# Example data for Export; replace with your actual data
export_data <- rnorm(364, mean = 8.58, sd = 0.26)

# Generate 2D kernel density estimate
kde_export <- kde2d(export_data, export_data, n = 100)

# Save the 3D plot as a PNG file
png("3d_kernel_density_export.png", width = 800, height = 600)

# Create 3D surface plot
plot_ly(x = kde_export$x, y = kde_export$y, z = kde_export$z, type = 'surface') %>%
  layout(title = "3D Kernel Density for Export",
         scene = list(
           xaxis = list(title = "Export"),
           yaxis = list(title = "Export"),
           zaxis = list(title = "Density")),
         coloraxis = list(colorscale = 'Viridis')) # Use a colorful scale

# Close the device
dev.off()
# ----


#Appropriate Number of Lags
# ----
install.packages("vars")
library(vars)

# Use the VARselect function to determine the lag order
lag_selection <- VARselect(fe_data, lag.max = 10, type = "const")

# Print the results
print(lag_selection)

#Based on the BIC (Schwarz criterion) which penalizes model complexity more heavily than AIC,
#the appropriate lag is 3. The model performs well with the least complexity.
# ----


#ARIMA

describe(fe_data_d)
gdp <- ts(fe_data_d$d_GDP, start = c(1994, 1), frequency = 12)
export <- ts(fe_data_d$d_Export, start = c(1994, 1), frequency = 12)
import <- ts(fe_data_d$d_Import, start = c(1994, 1), frequency = 12)
exchange <- ts(fe_data_d$d_Exchange, start = c(1994, 1), frequency = 12)

export_orig <- ts(fe_data$Export, start = c(1994, 1), frequency = 12)
#simple AR for exports

#Determine lag order
# Fit AR models with increasing lag order and store AIC/BIC values
max_lags <- 12  # Set maximum lags to consider
aic_values <- numeric(max_lags)
bic_values <- numeric(max_lags)

for (p in 1:max_lags) {
  model <- dynlm(export ~ L(export, 1:p))
  aic_values[p] <- AIC(model)
  bic_values[p] <- BIC(model)
}

# Combine results into a data frame for easier viewing
results <- data.frame(Lags = 1:max_lags, AIC = aic_values, BIC = bic_values)
print(results)

# Find the optimal number of lags based on AIC and BIC
optimal_lag_aic <- which.min(aic_values)
optimal_lag_bic <- which.min(bic_values)

cat("Optimal lag based on AIC:", optimal_lag_aic, "\n")
cat("Optimal lag based on BIC:", optimal_lag_bic, "\n")


# Set up the PNG device
png("acf_pacf_export.png", width = 800, height = 400, res = 100)  # Adjust the resolution and size as needed

# Plot ACF and PACF
par(mfrow = c(1, 2))  # Set up the plotting area for two plots
Acf(export, main = "ACF of Export")  # ACF plot
Pacf(export, main = "PACF of Export")  # PACF plot

# Close the PNG device
dev.off()


#Automatically selecty the ar model
arima_export <- arima(export, order = c(12, 0, 12))

# Summary of the model
summary(arima_export)

checkresiduals(arima_export)

forecasted_values <- forecast(arima_export, h = 50)
# Plot the forecast
plot(forecasted_values)


# Extract residuals from the fitted model
residuals_export <- residuals(arima_export)
#residuals_export_control <- residuals(export_ar_control)


# Perform the Ljung-Box test
# Specify the number of lags you want to test; here we use 12 for monthly data
box_export <- Box.test(residuals_export, lag = 12, type = "Ljung-Box")
#box_export_control <- Box.test(residuals_export_control, lag = 12, type = "Ljung-Box")

# Display the test result
print(box_export)
#print(box_export_control)



#KS Test - normality
ks_test <- ks.test(residuals_export, "pnorm", mean = mean(residuals_export), sd = sd(residuals_export))

# Display the test result
print(ks_test)


# Open PNG device to save the plot
png("qq_plot_export.png", width = 800, height = 600, res = 100)

# Create a Q-Q plot
qqnorm(export, main = "Q-Q Plot of Export")
qqline(export, col = "red")  # Add a reference line for normality

# Close the PNG device
dev.off()



#LM Test

# Convert residuals to a numeric vector
residuals_vector <- as.numeric(residuals_export)

# Create a lagged version of the residuals
lagged_residuals <- stats::lag(residuals_vector, -1)  # Using stats::lag

# Remove NA values created by lagging
combined_data <- na.omit(data.frame(residuals = residuals_vector, lagged = lagged_residuals))

# Create a linear model with residuals
lm_model <- lm(residuals ~ lagged, data = combined_data)

# Perform the Breusch-Godfrey test on the linear model
lm_test_results <- bgtest(lm_model)

# Print the test results
print(lm_test_results)


#Terasvirta Test
terasvirta_test <- terasvirta.test(export, lag = 12)

# Display the test results
print(terasvirta_test)

#there is nonlinearity



#LSTAR model

lstar1 <- lstar(export, m=17, trace=TRUE, include = c("const", "trend","none", "both"))
summary(lstar1)
residuals(lstar1) #for appendix

png("lstar.png", width = 800, height = 400, res = 100)
plot(lstar1)



# Generate forecast for the next 50 periods
forecast_horizon <- 50
lstar_forecast <- predict(lstar1, n.ahead = forecast_horizon)

# Since the predict function returns a numeric vector, we can directly use it
forecast_ts <- ts(lstar_forecast, start = end(export)[1] + 1/12, frequency = 12)

# Plot the original data and forecast
plot(export, xlim = c(start(export)[1], end(forecast_ts)[1]), 
     main = "LSTAR Forecast for Export", ylab = "Export", xlab = "Time", col = "blue", lwd = 2)
lines(forecast_ts, col = "red", lwd = 2)  # Add the forecasted values
legend("topleft", legend = c("Original Data", "Forecast"), col = c("blue", "red"), lty = 1, lwd = 2)

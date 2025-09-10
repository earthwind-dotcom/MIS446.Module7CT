# Name: Irwin Ortega
# Course: MIS446
# Module: 7

# Step 2: Load package, subset data, build model, calculate CIs

# Load the MASS package
library(MASS)

# Load the Cars93 data set
data(Cars93)

# Find the median of EngineSize for subsetting
median_engine_size <- median(Cars93$EngineSize)
cat("Median EngineSize for full Cars93 dataset:", median_engine_size, "\n\n")

# Subset the Cars93 data set:
# - Exclude vehicles with EngineSize less than the median
# - Exclude all variables except EngineSize and MPG.city
# First, filter rows based on EngineSize
filtered_Cars93 <- Cars93[Cars93$EngineSize >= median_engine_size, ]

# Then, select only the desired columns (EngineSize and MPG.city)
# This creates our smaller_Cars93 dataset.
smaller_Cars93 <- filtered_Cars93[, c("EngineSize", "MPG.city")]

# Display the number of rows and variable names in the smaller dataset for verification
cat("Number of rows in the smaller data set:", nrow(smaller_Cars93), "\n")
cat("Variable names in the smaller data set:", names(smaller_Cars93), "\n\n")

# Build a simple linear regression model
# MPG.city as the dependent variable (response)
# EngineSize as the independent variable (predictor)
regression_model <- lm(MPG.city ~ EngineSize, data = smaller_Cars93)

# Display a summary of the regression model to get coefficients and R-squared
summary(regression_model)

# Write down the linear regression equation based on the model's coefficients.
# From the summary, the intercept estimate is 23.5075 and the EngineSize estimate is -1.3602.
# The regression equation: MPG.city_hat = 23.5075 - 1.3602 * EngineSize

# Calculate the 95% confidence interval estimate of the regression coefficient of EngineSize
conf_interval_95 <- confint(regression_model, "EngineSize", level = 0.95)
cat("95% Confidence Interval for EngineSize coefficient:\n")
print(conf_interval_95)

# Calculate the 99% confidence interval estimate of the regression coefficient of EngineSize
conf_interval_99 <- confint(regression_model, "EngineSize", level = 0.99)
cat("\n99% Confidence Interval for EngineSize coefficient:\n")
print(conf_interval_99)


# Step 3: Print current date and time and username before plotting/predictions
cat("\n--- Starting Residual Plot and Predictions ---\n")
print(Sys.time())
print(Sys.getenv("username"))
cat("\n")


# Step 4: Display a residual plot and make predictions

# Display a residual plot of the simple regression model
# This plot helps assess the assumptions of linear regression, such as linearity and constant variance.
# Removed explicit xlab, ylab, main as plot.lm (default for lm objects) provides these automatically.
plot(regression_model, which = 1) 

# Define the new EngineSize values for prediction
new_engine_sizes <- data.frame(EngineSize = c(3.00, 3.50, 4.00, 4.50, 5.00))

# Use the regression equation to find the predicted values of MPG.city
# The 'predict()' function uses the built regression model and new data to make predictions.
predicted_mpg_city <- predict(regression_model, newdata = new_engine_sizes)

# Display the predicted values
cat("Predicted MPG.city values for given EngineSizes:\n")
predicted_df <- data.frame(EngineSize = new_engine_sizes$EngineSize, Predicted_MPG.city = predicted_mpg_city)
print(predicted_df)


# Step 5: Print current date and time and username after calculations
cat("\n--- All Calculations and Plots Completed ---\n")
print(Sys.time())
print(Sys.getenv("username"))

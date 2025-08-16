# Ensure the dplyr package is loaded
library(dplyr)

df <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/allclean.csv")

# 1. Calculate split points: split by row count ratio
# Get the total number of rows in the dataframe
total_rows <- nrow(df)

# Calculate the number of rows for the training set (e.g., 80%)
train_rows <- floor(total_rows * 0.8)

# 2. Perform time series split
# Training set: from the first row to the train_rows row
df_train <- df[1:train_rows, ]

# Test set: from train_rows + 1 row to the last row
df_test <- df[(train_rows + 1):total_rows, ]

# 3. Check the dimensions and date ranges of the split dataframes
print("\nTraining set dimensions:")
print(dim(df_train))
print("Training set date range:")
print(range(df_train$Date)) # Assuming Date column is of date type
print("\nTest set dimensions:")
print(dim(df_test))
print("Test set date range:")
print(range(df_test$Date)) # Assuming Date column is of date type

# Check the number of NA values in the target variable and features again to ensure no surprises
print("\nNumber of NA values in the training set target variable:")
print(sum(is.na(df_train$Target_EON_LogReturn)))
print("\nNumber of NA values in the test set target variable:")
print(sum(is.na(df_test$Target_EON_LogReturn)))

write.csv(df_train, file = "D:/Personal/study/CS/PythonSeminar/github/Stock/step4/cleantrain.csv", row.names = FALSE)
write.csv(df_test, file = "D:/Personal/study/CS/PythonSeminar/github/Stock/step4/cleantest.csv", row.names = FALSE)

names(df)

library(zoo)
library(dplyr)
library(broom)

# Set window size
window_size <- 30

# Keep the variables you want to use
rolling_df <- df_train %>%
  select(Date, Target_EON_LogReturn,
         # Key electricity-related variables (current and multiple lags)
         Elec_Pred_DailyChange, Elec_Pred_DailyChange_Lag1, Elec_Pred_DailyChange_Lag2, Elec_Pred_DailyChange_Lag3,
         
         # EON price volatility and trading indicators, multiple lags
         EON_LogReturn_Lag1, EON_LogReturn_Lag2, EON_LogReturn_Lag3,
         EON_DailyVolatility_Lag1, EON_DailyVolatility_Lag2, EON_DailyVolatility_Lag3,
         EON_Volume_PctChange_Lag1, EON_Volume_PctChange_Lag2, EON_Volume_PctChange_Lag3,
         EON_TradingValue_EUR_PctChange_Lag1, EON_TradingValue_EUR_PctChange_Lag2, EON_TradingValue_EUR_PctChange_Lag3,
         EON_Gap_Pct_Lag1, EON_Gap_Pct_Lag2, EON_Gap_Pct_Lag3,
         
         # External market indicators, multiple lags
         DAX_LogReturn_Lag1, DAX_LogReturn_Lag2, DAX_LogReturn_Lag3,
         Gas_LogReturn_Lag1, Gas_LogReturn_Lag2, Gas_LogReturn_Lag3,
         VDAXNEW_LogReturn_Lag1, VDAXNEW_LogReturn_Lag2, VDAXNEW_LogReturn_Lag3,
         WTI_LogReturn_Lag1, WTI_LogReturn_Lag2, WTI_LogReturn_Lag3
  ) %>%
  arrange(Date) %>%
  na.omit()

# Create an empty list to store regression results
results <- list()

# Rolling window regression loop
for (i in seq_len(nrow(rolling_df) - window_size)) {
  window_data <- rolling_df[i:(i + window_size - 1), ]
  
  # Fit the model
  fit <- lm(Target_EON_LogReturn ~ ., data = window_data[, -1])  # Exclude Date column
  
  # Save predictions, coefficients, etc.
  pred <- predict(fit, newdata = rolling_df[i + window_size, , drop = FALSE])
  actual <- rolling_df$Target_EON_LogReturn[i + window_size]
  date <- rolling_df$Date[i + window_size]
  
  results[[i]] <- list(date = date,
                       prediction = pred,
                       actual = actual,
                       model = fit)
}

# Extract results into a data.frame
rolling_results <- do.call(rbind, lapply(results, function(x) {
  data.frame(Date = x$date,
             Predicted = x$prediction,
             Actual = x$actual,
             Residual = x$actual - x$prediction)
}))

head(rolling_results)
summary(rolling_results$Actual)
summary(rolling_results$Predicted)

rolling_results$Date <- as.Date(rolling_results$Date)  # If it's pure date

# Plot
ggplot(rolling_results, aes(x = Date)) +
  geom_line(aes(y = scale(Actual), color = "Actual"), size = 1) +
  geom_line(aes(y = scale(Predicted), color = "Predicted"), size = 1) +
  labs(title = "Predicted vs Actual Values (Standardized)",
       x = "Date",
       y = "Standardized Value",
       color = "Data Type") +
  theme_minimal()

library(dplyr)
library(ggplot2)
library(tseries)  # For Ljung-Box test

# Calculate overall error metrics (based on all prediction points)
mse <- mean((rolling_results$Residual)^2)
mae <- mean(abs(rolling_results$Residual))

# Calculate R-squared, based on the correlation squared between actual and predicted values
r2 <- cor(rolling_results$Actual, rolling_results$Predicted)^2

cat("Overall model performance metrics:\n")
cat(sprintf("Mean Squared Error (MSE): %.6f\n", mse))
cat(sprintf("Mean Absolute Error (MAE): %.6f\n", mae))
cat(sprintf("Coefficient of Determination (R²): %.4f\n", r2))

# Residual autocorrelation test — Ljung-Box test
ljung_box_test <- Box.test(rolling_results$Residual, lag = 10, type = "Ljung-Box")
cat("\nLjung-Box test results for residuals:\n")
print(ljung_box_test)

library(ggplot2)

# Plot
ggplot(rolling_results, aes(x = Date, y = Residual)) +
  geom_col(fill = ifelse(rolling_results$Residual >= 0, "steelblue", "tomato"),
           width = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(title = "Residuals over Time from Rolling Regression",
       subtitle = "Positive = underestimation, Negative = overestimation",
       x = "Date",
       y = "Residual (Actual - Predicted)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Residual Distribution Histogram
ggplot(rolling_results, aes(x = Residual)) +
  geom_histogram(binwidth = 0.001, fill = "skyblue", color = "black", alpha = 0.7) +
  labs(title = "Residual Distribution Histogram",
       x = "Residual",
       y = "Frequency") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Apply to the test set
# Training set data from the last window
last_window_data <- rolling_df[(nrow(rolling_df) - window_size + 1):nrow(rolling_df), ]

# Fit the model for the last window
final_fit <- lm(Target_EON_LogReturn ~ ., data = last_window_data[, -1])

# Test set using the same feature columns (ensure column names match)
test_data <- df_test %>%
  select(Date, Target_EON_LogReturn,
         Elec_Pred_DailyChange, Elec_Pred_DailyChange_Lag1, Elec_Pred_DailyChange_Lag2, Elec_Pred_DailyChange_Lag3,
         EON_LogReturn_Lag1, EON_LogReturn_Lag2, EON_LogReturn_Lag3,
         EON_DailyVolatility_Lag1, EON_DailyVolatility_Lag2, EON_DailyVolatility_Lag3,
         EON_Volume_PctChange_Lag1, EON_Volume_PctChange_Lag2, EON_Volume_PctChange_Lag3,
         EON_TradingValue_EUR_PctChange_Lag1, EON_TradingValue_EUR_PctChange_Lag2, EON_TradingValue_EUR_PctChange_Lag3,
         EON_Gap_Pct_Lag1, EON_Gap_Pct_Lag2, EON_Gap_Pct_Lag3,
         DAX_LogReturn_Lag1, DAX_LogReturn_Lag2, DAX_LogReturn_Lag3,
         Gas_LogReturn_Lag1, Gas_LogReturn_Lag2, Gas_LogReturn_Lag3,
         VDAXNEW_LogReturn_Lag1, VDAXNEW_LogReturn_Lag2, VDAXNEW_LogReturn_Lag3,
         WTI_LogReturn_Lag1, WTI_LogReturn_Lag2, WTI_LogReturn_Lag3) %>%
  na.omit()

# Use the trained final_fit model to predict the test set
test_predictions <- predict(final_fit, newdata = test_data[, -1])  # Exclude Date column

# Combine results
test_results <- data.frame(
  Date = test_data$Date,
  Actual = test_data$Target_EON_LogReturn,
  Predicted = test_predictions,
  Residual = test_data$Target_EON_LogReturn - test_predictions
)

head(test_results)

# Calculate test set MSE, MAE, R2
mse_test <- mean(test_results$Residual^2)
mae_test <- mean(abs(test_results$Residual))
r2_test <- cor(test_results$Actual, test_results$Predicted)^2

cat("Overall performance metrics for the test set:\n")
cat(sprintf("Mean Squared Error (MSE): %.6f\n", mse_test))
cat(sprintf("Mean Absolute Error (MAE): %.6f\n", mae_test))
cat(sprintf("Coefficient of Determination (R²): %.4f\n", r2_test))

# Ljung-Box test for residual autocorrelation
ljung_test_test <- Box.test(test_results$Residual, lag = 3, type = "Ljung-Box")
cat("\nLjung-Box test results for test set residuals:\n")
print(ljung_test_test)

Sys.setlocale("LC_TIME", "C")  # or "en_US.UTF-8" depending on system support

# Plot
ggplot(test_results, aes(x = Date)) +
  geom_line(aes(y = scale(Actual), color = "Actual"), size = 1) +
  geom_line(aes(y = scale(Predicted), color = "Predicted"), size = 1) +
  labs(title = "Predicted vs Actual Values (Standardized)",
       x = "Date",
       y = "Standardized Value",
       color = "Data Type") +
  scale_x_date(date_labels = "%b %Y") +  # Set format to "Jul 2022"
  theme_minimal()

ggplot(test_results, aes(x = Date, y = Residual)) +
  geom_col(fill = ifelse(test_results$Residual >= 0, "steelblue", "tomato"),
           width = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(title = "Residuals over Time from Rolling Regression",
       subtitle = "Positive = underestimation, Negative = overestimation",
       x = "Date",
       y = "Residual (Actual - Predicted)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Residual Distribution Histogram
ggplot(test_results, aes(x = Residual)) +
  geom_histogram(binwidth = 0.001, fill = "skyblue", color = "black", alpha = 0.7) +
  labs(title = "Residual Distribution Histogram",
       x = "Residual",
       y = "Frequency") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

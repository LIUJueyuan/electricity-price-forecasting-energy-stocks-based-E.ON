df <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step4/cleantrain.csv")

library(dplyr)
library(sandwich)
library(lmtest)
library(zoo)
library(sandwich)

run_overlapping_regression <- function(df,
                                       date_col = "Date",
                                       price_col = "Price",
                                       elec_col = "Elec",
                                       extra_factors = NULL,
                                       horizon_days = 5,
                                       rolling_window = 100) {
  # 1. Preprocessing: Calculate daily electricity price growth rate EG_t
  df <- df %>%
    arrange(.data[[date_col]]) %>%
    mutate(
      EG_t = (.data[[elec_col]] - lag(.data[[elec_col]], 1)) / abs(lag(.data[[elec_col]], 1)),
      FuturePrice = lead(!!sym(price_col), horizon_days),
      FutureLogReturn = log(FuturePrice) - log(!!sym(price_col))
    ) %>%
    filter(!is.na(EG_t) & !is.na(FutureLogReturn))
  
  # 2. Construct the set of regression variables
  regressors <- c("EG_t", extra_factors)
  
  # 3. Prepare storage for rolling window regression results
  results_list <- list()
  
  n <- nrow(df)
  
  for (start_idx in 1:(n - rolling_window + 1)) {
    window_df <- df[start_idx:(start_idx + rolling_window -1), ]
    
    # Build the formula
    formula_str <- paste("FutureLogReturn ~", paste(regressors, collapse = " + "))
    model <- lm(as.formula(formula_str), data = window_df)
    
    # HAC robust standard errors
    robust_se <- sqrt(diag(vcovHAC(model)))
    coefs <- coef(model)
    t_stats <- coefs / robust_se
    p_values <- 2 * pt(-abs(t_stats), df = model$df.residual)
    r_squared <- summary(model)$r.squared
    adj_r_squared <- summary(model)$adj.r.squared
    
    res <- data.frame(
      Date = window_df[[date_col]][rolling_window],  # Last day of the window
      Window_Start = window_df[[date_col]][1],
      Window_End = window_df[[date_col]][rolling_window],
      Term = names(coefs),
      Estimate = coefs,
      Robust_SE = robust_se,
      t_stat = t_stats,
      p_value = p_values,
      R_squared = r_squared,
      Adj_R_squared = adj_r_squared,
      row.names = NULL
    )
    
    results_list[[start_idx]] <- res
  }
  
  # Combine all window results
  results_df <- bind_rows(results_list)
  return(results_df)
}

names(df)

# Assume df has columns: Date, Price, Elec, Volume_Change, Volatility
results <- run_overlapping_regression(
  df = df,
  date_col = "Date",
  price_col = "EON_Close",
  elec_col = "Elec_Pred_DailyChange",
  extra_factors = c(
    "Elec_Pred_DailyChange_Lag1",
    "Elec_Pred_DailyChange_Lag2",
    "Elec_Pred_DailyChange_Lag3",
    "EON_LogReturn_Lag1",
    "EON_LogReturn_Lag2",
    "EON_LogReturn_Lag3",
    "EON_DailyVolatility_Lag1",
    "EON_DailyVolatility_Lag2",
    "EON_DailyVolatility_Lag3",
    "EON_Volume_PctChange_Lag1",
    "EON_Volume_PctChange_Lag2",
    "EON_Volume_PctChange_Lag3",
    "EON_TradingValue_EUR_PctChange_Lag1",
    "EON_TradingValue_EUR_PctChange_Lag2",
    "EON_TradingValue_EUR_PctChange_Lag3",
    "EON_Gap_Pct_Lag1",
    "EON_Gap_Pct_Lag2",
    "EON_Gap_Pct_Lag3",
    "DAX_LogReturn_Lag1",
    "DAX_LogReturn_Lag2",
    "DAX_LogReturn_Lag3",
    "Gas_LogReturn_Lag1",
    "Gas_LogReturn_Lag2",
    "Gas_LogReturn_Lag3",
    "VDAXNEW_LogReturn_Lag1",
    "VDAXNEW_LogReturn_Lag2",
    "VDAXNEW_LogReturn_Lag3"
  ),
  horizon_days = 5,
  rolling_window = 100
)

library(dplyr)

factor_summary <- results %>%
  group_by(Term) %>%
  summarise(
    Avg_Estimate = mean(Estimate, na.rm = TRUE),
    SD_Estimate = sd(Estimate, na.rm = TRUE),
    Mean_p_value = mean(p_value, na.rm = TRUE),
    Pct_Significant = mean(p_value < 0.05, na.rm = TRUE),
    Count = n()
  ) %>%
  arrange(desc(Pct_Significant))

print(head(factor_summary, 29))

library(ggplot2)
library(dplyr)

# Filter the factors you are interested in, such as "Elec_Pred_DailyChange_Lag1" and "EON_DailyVolatility_Lag1"
plot_data1 <- results %>%
  filter(Term %in% c("Elec_Pred_DailyChange_Lag1", "EON_DailyVolatility_Lag1")) %>%
  mutate(Significant = p_value < 0.05)

ggplot(plot_data1, aes(x = Date, y = Estimate, color = Term)) +
  geom_line(linewidth = 1) +
  geom_point(aes(shape = Significant), size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_shape_manual(values = c(16, 17), labels = c("Not Significant", "Significant")) +
  labs(
    title = "Trend of Key Factor Coefficients under Rolling Windows",
    y = "Regression Coefficient Estimate",
    shape = "Significance (p < 0.05)",
    color = "Factor"
  ) +
  theme_minimal()

ggplot(results, aes(x = Date, y = Estimate, color = Term, group = Term)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray70") +
  facet_wrap(~ Term, scales = "free_y") +
  labs(title = "Trend of Factor Coefficients under Rolling Windows", y = "Coefficient", x = "Date") +
  theme_minimal() +
  theme(legend.position = "none")

ggplot(results, aes(x = Date, y = p_value, color = Term, group = Term)) +
  geom_line() +
  geom_hline(yintercept = 0.05, linetype = "dashed", color = "red") +
  facet_wrap(~ Term, scales = "free_y") +
  labs(title = "Trend of Factor p-values under Rolling Windows", y = "p-value", x = "Date") +
  theme_minimal() +
  theme(legend.position = "none")

# The following tests which rolling window length is more appropriate
library(dplyr)
library(broom)

run_rolling_regression <- function(data, window_size, date_col = "Date", target_col = "Target_EON_LogReturn", pred_col = "Elec_Pred_DailyChange_Lag1") {
  data <- data %>% arrange(!!sym(date_col))
  
  n <- nrow(data)
  results_list <- list()
  
  for (start_idx in 1:(n - window_size + 1)) {
    window_data <- data[start_idx:(start_idx + window_size -1), ]
    
    model <- lm(as.formula(paste(target_col, "~", pred_col)), data = window_data)
    tidy_res <- broom::tidy(model)
    
    coef_pred <- tidy_res %>% filter(term == pred_col)
    coef_intercept <- tidy_res %>% filter(term == "(Intercept)")
    
    results_list[[start_idx]] <- data.frame(
      Date = window_data[[date_col]][window_size],
      WindowSize = window_size,
      Estimate = coef_pred$estimate,
      StdError = coef_pred$std.error,
      t_value = coef_pred$statistic,
      p_value = coef_pred$p.value,
      Intercept = coef_intercept$estimate
    )
  }
  
  do.call(rbind, results_list)
}

results_50 <- run_rolling_regression(df, 50)
results_75 <- run_rolling_regression(df, 75)
results_100 <- run_rolling_regression(df, 100)

all_results <- bind_rows(results_50, results_75, results_100)

plot_data <- all_results %>%
  mutate(Date = as.Date(Date)) %>%
  arrange(Date)

library(ggplot2)

ggplot(plot_data, aes(x = Date, y = Estimate, color = factor(WindowSize), group = factor(WindowSize))) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  labs(title = "Trend of Coefficients under Different Rolling Windows", y = "Estimate", color = "Window Size") +
  theme_minimal()

ggplot(plot_data, aes(x = Date, y = p_value, color = factor(WindowSize), group = factor(WindowSize))) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.05, linetype = "dashed", color = "gray") +
  labs(title = "Trend of p-values under Different Rolling Windows", y = "p-value", color = "Window Size") +
  theme_minimal()

library(dplyr)

summary_stats <- plot_data %>%
  group_by(WindowSize) %>%
  summarise(
    coef_mean = mean(Estimate, na.rm = TRUE),
    coef_sd = sd(Estimate, na.rm = TRUE),
    pval_signif_pct = mean(p_value < 0.05, na.rm = TRUE)
  ) %>%
  arrange(desc(pval_signif_pct))

print(summary_stats)

# Load the test set
df_test <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step4/cleantest.csv")

# Prepare test set data (same preprocessing as training set)
df_test <- df_test %>%
  arrange(Date) %>%
  mutate(
    EG_t = (Elec_Pred_DailyChange - lag(Elec_Pred_DailyChange)) / abs(lag(Elec_Pred_DailyChange)),
    FuturePrice = lead(EON_Close, 5),
    FutureLogReturn = log(FuturePrice) - log(EON_Close)
  ) %>%
  filter(!is.na(EG_t) & !is.na(FutureLogReturn))

# Get coefficients from the last window of the training set rolling regression results (assume stored in results)
last_window_coefs <- results %>%
  filter(Window_End == max(Window_End)) %>%
  select(Term, Estimate) %>%
  tidyr::spread(key = Term, value = Estimate)

# Construct prediction function
predict_future_logreturn <- function(row, coefs) {
  # Linear regression prediction: β0 + β1 * EG_t + β2 * extra_factors + ...
  # Note that "(Intercept)" in Term is the intercept
  pred <- coefs[["(Intercept)"]]
  
  for (term in names(coefs)) {
    if (term == "(Intercept)") next
    if (term %in% names(row)) {
      pred <- pred + coefs[[term]] * row[[term]]
    }
  }
  return(pred)
}

# Predict each row in the test set
library(purrr)

df_test$Predicted_FutureLogReturn <- pmap_dbl(df_test, ~ predict_future_logreturn(list(...), last_window_coefs))

# Calculate errors and metrics
df_test <- df_test %>%
  mutate(Residual = FutureLogReturn - Predicted_FutureLogReturn)

mse_test <- mean(df_test$Residual^2, na.rm = TRUE)
mae_test <- mean(abs(df_test$Residual), na.rm = TRUE)
r2_test <- cor(df_test$FutureLogReturn, df_test$Predicted_FutureLogReturn, use = "complete.obs")^2

cat(sprintf("Test set Mean Squared Error (MSE): %.6f\n", mse_test))
cat(sprintf("Test set Mean Absolute Error (MAE): %.6f\n", mae_test))
cat(sprintf("Test set Coefficient of Determination (R²): %.4f\n", r2_test))

library(dplyr)
library(caret)
library(randomForest)

# 1. Add classification label UpDown: 1 for rise, 0 for fall
df_class <- df_test %>%
  mutate(
    EG_t = (Elec_Pred_DailyChange - lag(Elec_Pred_DailyChange)) / abs(lag(Elec_Pred_DailyChange)),
    FuturePrice = lead(EON_Close, 5),
    FutureLogReturn = log(FuturePrice) - log(EON_Close),
    UpDown = ifelse(FutureLogReturn > 0, 1, 0)
  ) %>%
  filter(!is.na(EG_t) & !is.na(FutureLogReturn) & !is.na(UpDown))

# 2. Select feature columns
features <- c(
  "EG_t",
  "Elec_Pred_DailyChange_Lag1",
  "Elec_Pred_DailyChange_Lag2",
  "Elec_Pred_DailyChange_Lag3",
  "EON_LogReturn_Lag1",
  "EON_LogReturn_Lag2",
  "EON_LogReturn_Lag3",
  "EON_DailyVolatility_Lag1",
  "EON_DailyVolatility_Lag2",
  "EON_DailyVolatility_Lag3",
  "EON_Volume_PctChange_Lag1",
  "EON_Volume_PctChange_Lag2",
  "EON_Volume_PctChange_Lag3",
  "EON_TradingValue_EUR_PctChange_Lag1",
  "EON_TradingValue_EUR_PctChange_Lag2",
  "EON_TradingValue_EUR_PctChange_Lag3",
  "EON_Gap_Pct_Lag1",
  "EON_Gap_Pct_Lag2",
  "EON_Gap_Pct_Lag3",
  "DAX_LogReturn_Lag1",
  "DAX_LogReturn_Lag2",
  "DAX_LogReturn_Lag3",
  "Gas_LogReturn_Lag1",
  "Gas_LogReturn_Lag2",
  "Gas_LogReturn_Lag3",
  "VDAXNEW_LogReturn_Lag1",
  "VDAXNEW_LogReturn_Lag2",
  "VDAXNEW_LogReturn_Lag3"
)

# 3. Split training set and validation set
set.seed(123)
train_index <- createDataPartition(df_class$UpDown, p = 0.8, list = FALSE)
train_data <- df_class[train_index, ]
test_data <- df_class[-train_index, ]

# 4. Train random forest classification model
rf_model <- randomForest(
  formula = as.formula(paste("factor(UpDown) ~", paste(features, collapse = " + "))),
  data = train_data,
  ntree = 300,
  importance = TRUE
)

# 5. Predict and evaluate
pred_probs <- predict(rf_model, test_data, type = "prob")[,2]
pred_classes <- ifelse(pred_probs > 0.5, 1, 0)
conf_matrix <- confusionMatrix(factor(pred_classes), factor(test_data$UpDown), positive = "1")
print(conf_matrix)

# Rolling window prediction
df_rolling <- df_test %>%
  arrange(Date) %>%
  mutate(
    FuturePrice = lead(EON_Close, 5),
    FutureLogReturn = log(FuturePrice) - log(EON_Close),
    Direction = ifelse(FutureLogReturn > 0, 1, 0)
  ) %>%
  filter(!is.na(Direction))

run_rolling_classification <- function(df, features, target = "Direction", window = 100, horizon = 5) {
  n <- nrow(df)
  pred_results <- data.frame()
  
  library(glmnet)
  
  for (i in 1:(n - window - horizon + 1)) {
    train_data <- df[i:(i + window - 1), ]
    test_idx <- i + window + horizon - 1
    if (test_idx > n) break
    test_data <- df[test_idx, ]
    
    x_train <- as.matrix(train_data[, features])
    y_train <- train_data[[target]]
    
    # Train logistic regression with L2 regularization (alpha=0)
    cvfit <- cv.glmnet(x_train, y_train, family = "binomial", alpha = 0)
    best_lambda <- cvfit$lambda.min
    
    pred_prob <- predict(cvfit, newx = as.matrix(test_data[, features]), s = best_lambda, type = "response")
    pred <- ifelse(pred_prob > 0.5, 1, 0)
    
    pred_results <- rbind(pred_results, data.frame(
      Date = test_data$Date,
      Actual = test_data[[target]],
      Predicted = pred,
      Prob = pred_prob
    ))
  }
  
  return(pred_results)
}

names(df)

features <- c(
  "Elec_Pred_DailyChange",
  "Elec_Pred_DailyChange_Lag1",
  "Elec_Pred_DailyChange_Lag2",
  "Elec_Pred_DailyChange_Lag3",
  "EON_LogReturn_Lag1",
  "EON_LogReturn_Lag2",
  "EON_LogReturn_Lag3",
  "EON_DailyVolatility_Lag1",
  "EON_DailyVolatility_Lag2",
  "EON_DailyVolatility_Lag3",
  "EON_Volume_PctChange_Lag1",
  "EON_Volume_PctChange_Lag2",
  "EON_Volume_PctChange_Lag3",
  "EON_TradingValue_EUR_PctChange_Lag1",
  "EON_TradingValue_EUR_PctChange_Lag2",
  "EON_TradingValue_EUR_PctChange_Lag3",
  "EON_Gap_Pct_Lag1",
  "EON_Gap_Pct_Lag2",
  "EON_Gap_Pct_Lag3",
  "DAX_LogReturn_Lag1",
  "DAX_LogReturn_Lag2",
  "DAX_LogReturn_Lag3",
  "Gas_LogReturn_Lag1",
  "Gas_LogReturn_Lag2",
  "Gas_LogReturn_Lag3",
  "VDAXNEW_LogReturn_Lag1",
  "VDAXNEW_LogReturn_Lag2",
  "VDAXNEW_LogReturn_Lag3"
)

result_class <- run_rolling_classification(df_rolling, features, window = 100, horizon = 5)

library(caret)

conf_matrix <- confusionMatrix(
  factor(result_class$Predicted),
  factor(result_class$Actual),
  positive = "1"
)

print(conf_matrix)

library(ggplot2)

ggplot(df_test, aes(x = FutureLogReturn, y = Predicted_FutureLogReturn)) +
  geom_point(alpha = 0.6, color = "#2C77B2") +
  geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  labs(
    title = "Actual vs Predicted 5-Day Log Returns",
    x = "Actual Future Log Return",
    y = "Predicted Log Return"
  ) +
  theme_minimal()

library(ggplot2)

ggplot(results, aes(x = Date, y = Estimate, color = Term, group = Term)) +
  geom_line(linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
  facet_wrap(~ Term, scales = "free_y") +
  labs(
    title = "Evolution of Regression Factor Coefficients under Rolling Windows",
    subtitle = "Each plot represents the change in a factor's coefficient over different time windows",
    x = "Date",
    y = "Regression Coefficient Estimate"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

ggplot(results, aes(x = Date, y = p_value, color = Term, group = Term)) +
  geom_line(linewidth = 0.8) +
  geom_hline(yintercept = 0.05, linetype = "dashed", color = "red") +
  facet_wrap(~ Term, scales = "free_y") +
  labs(
    title = "Significance of Regression Factors (p-values) Over Time",
    subtitle = "The red line indicates the 5% significance level (p = 0.05)",
    x = "Date",
    y = "p-value"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

# Install and load pROC package (if not installed)
if (!require(pROC)) install.packages("pROC")
library(pROC)

# Use actual labels and probabilities from test_data
roc_obj <- roc(response = test_data$UpDown, predictor = pred_probs)

# Plot
plot(roc_obj, col = "#1f77b4", lwd = 2, main = "ROC Curve for Classification Model")
abline(a = 0, b = 1, lty = 2, col = "gray50")  # Reference line
text(0.6, 0.2, paste0("AUC = ", round(auc(roc_obj), 4)), col = "black", cex = 1.2)

library(ggplot2)

ggplot(data.frame(Actual = factor(test_data$UpDown), Prob = pred_probs),
       aes(x = Prob, fill = Actual)) +
  geom_histogram(position = "identity", bins = 30, alpha = 0.6) +
  labs(title = "Predicted Probability Distribution by Class",
       x = "Predicted Probability of Up (class 1)",
       y = "Count", fill = "Actual") +
  theme_minimal()
